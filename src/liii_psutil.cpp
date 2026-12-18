//
// Copyright (C) 2026 The Goldfish Scheme Authors
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.
//

// (liii psutil) 的 C++ glue：按 PID 查询进程身份、生命周期与资源信息，
// 以及系统启动时刻。三平台数据源集中在此文件，公共逻辑用 tbox 收敛。
//
// 重要约束：本模块中任何可能调用 s7_error（它会 longjmp）的栈帧，
// 都不得持有 std::string / std::vector 等带析构的局部对象——longjmp 跳过析构
// 在 MSVC 下会造成堆损坏（0xC0000374），且暴露时机与分配块大小相关，
// 表现为"某些消息长度才崩"的偶发崩溃。因此：
//   * 错误消息一律用栈缓冲 + snprintf 拼接；
//   * 平台查询结果用 POD 结构/数组回传，std::string 只允许出现在
//     自身不会抛错、且在抛错前已返回的辅助函数内部。
// 同理，不要在此处定义名为 glue_define 的 inline 函数：
// src/goldfish.hpp 已有 goldfish::glue_define，函数体不同的同名 inline 属于 ODR 违例。

#include "s7.h"
#include <cerrno>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <limits>
#include <string>
#include <vector>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#ifndef NOMINMAX
#define NOMINMAX
#endif
// windows.h 必须先于 psapi.h/tlhelp32.h，提供后者依赖的 Win32 类型和调用约定。
// clang-format off
#include <windows.h>
#include <psapi.h>
#include <shellapi.h>     // CommandLineToArgvW
#include <tlhelp32.h>
#include <winternl.h>     // PROCESS_BASIC_INFORMATION / PEB / RTL_USER_PROCESS_PARAMETERS
// clang-format on
#elif defined(__APPLE__)
#include <libproc.h>
#include <mach/mach_host.h>
#include <mach/mach_init.h>
#include <mach/mach_types.h>
#include <mach/vm_statistics.h>
#include <sys/param.h>
#include <sys/proc_info.h>
#include <sys/statvfs.h>
#include <sys/sysctl.h>
#include <sys/time.h>
#include <unistd.h>
#elif defined(__linux__)
#include <sys/statvfs.h>
#include <unistd.h>
#endif

// tbox 头放在所有 std 与平台头之后：它会拉入 windows.h 等平台头，
// 提前包含可能改变 std 头/Windows 宏状态，造成跨 TU 的 ABI 不一致。
#include <tbox/tbox.h>

namespace goldfish {
namespace psutil {

// 与 liii_os/liii_subprocess 一致：safe typed function，
// C 侧抛错（s7_error/longjmp）时不会留下未清的 gc-protect 栈帧。
inline void
define_glue (s7_scheme* sc, const char* name, const char* desc, s7_function f, s7_int required, s7_int optional) {
  s7_pointer cur_env= s7_curlet (sc);
  s7_pointer func   = s7_make_typed_function (sc, name, f, required, optional, false, desc, NULL);
  s7_int     loc    = s7_gc_protect (sc, func);
  s7_pointer symbol = s7_make_symbol (sc, name);
  s7_define (sc, cur_env, symbol, func);
  s7_gc_unprotect_at (sc, loc);
}

// ---------- 公共错误分类 ----------

// s7_error 会 longjmp，本帧不得持有带析构的局部对象（如 std::string），
// 否则跳过析构会在 MSVC 下造成堆损坏。消息一律用栈缓冲 + snprintf 拼接。
s7_pointer
error (s7_scheme* sc, const char* type, const char* operation, s7_int pid) {
  char message[256];
  snprintf (message, sizeof (message), "%s failed for process %lld", operation, (long long) pid);
  return s7_error (sc, s7_make_symbol (sc, type), s7_list (sc, 1, s7_make_string (sc, message)));
}

s7_pointer
system_error (s7_scheme* sc, const char* operation) {
  char message[256];
  snprintf (message, sizeof (message), "%s failed", operation);
  return s7_error (sc, s7_make_symbol (sc, "os-error"), s7_list (sc, 1, s7_make_string (sc, message)));
}

// 将 tbox 归一化错误态（tb_syserror_state：libc 侧映射 errno，Windows 侧映射 GetLastError）
// 翻译为对外的 Scheme 错误符号，取代各平台手写 errno/GetLastError 双映射。
s7_pointer
state_error (s7_scheme* sc, const char* operation, s7_int pid, std::size_t state) {
  if (state == TB_STATE_SYSERROR_NOT_FILEDIR) {
    return error (sc, "process-not-found-error", operation, pid);
  }
  if (state == TB_STATE_SYSERROR_NOT_PERM || state == TB_STATE_SYSERROR_NOT_ACCESS) {
    return error (sc, "permission-denied-error", operation, pid);
  }
  return error (sc, "os-error", operation, pid);
}

s7_pointer
errno_error (s7_scheme* sc, const char* operation, s7_int pid, int err) {
  // ESRCH 不在 tbox 映射表中，先行判定；其余交给 tb_syserror_state（读 libc errno）。
  if (err == ESRCH) {
    return error (sc, "process-not-found-error", operation, pid);
  }
  errno= err;
  return state_error (sc, operation, pid, tb_syserror_state ());
}

#if defined(_WIN32)
s7_pointer
windows_error (s7_scheme* sc, const char* operation, s7_int pid, unsigned long err) {
  if (err == ERROR_ACCESS_DENIED) {
    return error (sc, "permission-denied-error", operation, pid);
  }
  if (err == ERROR_INVALID_PARAMETER || err == ERROR_NOT_FOUND) {
    return error (sc, "process-not-found-error", operation, pid);
  }
  return error (sc, "os-error", operation, pid);
}

// Windows per-PID 查询统一返回 GetLastError 原始码，交给 windows_error 分类。
void*
win_open (s7_int pid, unsigned long& last_error) {
  HANDLE process= OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION, FALSE, (DWORD) pid);
  if (!process) last_error= GetLastError ();
  return process;
}
#endif

// 当前进程 pid：WASM 无进程概念，固定返回 1。
s7_int
current_pid () {
#if defined(_WIN32)
  return (s7_int) GetCurrentProcessId ();
#elif !defined(__EMSCRIPTEN__)
  return (s7_int) getpid ();
#else
  return 1;
#endif
}

// 校验可选 pid 参数：缺省取当前进程 pid；非整数报 type-error，pid<=0 报 value-error。
// 返回 NULL 表示校验通过。
s7_pointer
check_pid (s7_scheme* sc, s7_pointer args, const char* function, s7_int& pid) {
  if (s7_is_null (sc, args)) {
    pid= current_pid ();
    return NULL;
  }
  s7_pointer argument= s7_car (args);
  if (!s7_is_integer (argument)) {
    char message[128];
    snprintf (message, sizeof (message), "%s: pid must be an integer", function);
    return s7_error (sc, s7_make_symbol (sc, "type-error"), s7_list (sc, 2, s7_make_string (sc, message), argument));
  }
  pid= s7_integer (argument);
  if (pid <= 0) {
    return error (sc, "value-error", function, pid);
  }
  return NULL;
}

// 同 check_pid，但不做正数校验（pid<=0 交给调用方自行处理），供 pid-exists? 使用。
static s7_pointer
pid_argument (s7_scheme* sc, s7_pointer args, const char* function, s7_int& pid) {
  if (s7_is_null (sc, args)) {
    pid= current_pid ();
    return NULL;
  }
  s7_pointer argument= s7_car (args);
  if (!s7_is_integer (argument)) {
    char message[128];
    snprintf (message, sizeof (message), "%s: pid must be an integer", function);
    return s7_error (sc, s7_make_symbol (sc, "type-error"), s7_list (sc, 2, s7_make_string (sc, message), argument));
  }
  pid= s7_integer (argument);
  return NULL;
}

#if defined(__linux__)
// /proc/<pid>/status 一次性解析结果：name/ppid/state/threads 共用一次文件读取。
// POD 结构：解析结果要跨越"可能抛错"的 glue 栈帧，不能带析构对象。
struct linux_proc_status {
  char      name[256];
  long long ppid   = -1;
  char      state  = 0;
  long long threads= 0;
};

// 用 tbox 读取小文本文件的全部内容（/proc 伪文件 st_size 为 0，须循环读到 EOF）。
// 失败返回 false 并保留 tbox 侧错误态（tb_syserror_state 可查询）。
// 仅供不会抛错的辅助函数内部使用，调用方不得在可能 s7_error 的帧里持有其 std::string。
static bool
read_small_file (const char* path, std::string& out) {
  tb_file_ref_t file= tb_file_init (path, TB_FILE_MODE_RO);
  if (!file) return false;
  out.clear ();
  tb_byte_t buffer[4096];
  tb_long_t size;
  while ((size= tb_file_read (file, buffer, sizeof (buffer))) > 0) {
    out.append ((const char*) buffer, (size_t) size);
  }
  tb_file_exit (file);
  // size < 0 表示读取失败；size == 0 为 EOF。
  return size == 0;
}

// 读取并解析 /proc/<pid>/status。失败时返回 false 并设置 errno
// （ENOENT 表示进程不存在，EACCES 表示无权限）。
static bool
read_linux_proc_status (s7_int pid, linux_proc_status& out) {
  // 调用方可能传入未初始化的结构体，先显式清零再解析。
  out.name[0]     = '\0';
  out.ppid        = -1;
  out.state       = 0;
  out.threads     = 0;
  std::string path= "/proc/" + std::to_string (pid) + "/status";
  std::string text;
  if (!read_small_file (path.c_str (), text)) {
    // tbox libc 侧失败已设置 errno；统一经 tb_syserror_state 归一后还原 errno 语义。
    tb_size_t state= tb_syserror_state ();
    errno          = state == TB_STATE_SYSERROR_NOT_FILEDIR                                         ? ENOENT
                     : state == TB_STATE_SYSERROR_NOT_PERM || state == TB_STATE_SYSERROR_NOT_ACCESS ? EACCES
                                                                                                    : EIO;
    return false;
  }
  size_t pos= 0;
  while (pos < text.size ()) {
    size_t      eol = text.find ('\n', pos);
    size_t      len = (eol == std::string::npos ? text.size () : eol) - pos;
    const char* line= text.c_str () + pos;
    if (len > 5 && strncmp (line, "Name:\t", 6) == 0) {
      size_t name_len= len - 6;
      if (name_len >= sizeof (out.name)) name_len= sizeof (out.name) - 1;
      memcpy (out.name, line + 6, name_len);
      out.name[name_len]= '\0';
    }
    else if (len > 6 && strncmp (line, "State:\t", 7) == 0 && len > 7) {
      out.state= line[7];
    }
    else if (len > 5 && strncmp (line, "PPid:\t", 6) == 0) {
      out.ppid= strtoll (line + 6, NULL, 10);
    }
    else if (len > 8 && strncmp (line, "Threads:\t", 9) == 0) {
      out.threads= strtoll (line + 9, NULL, 10);
    }
    if (eol == std::string::npos) break;
    pos= eol + 1;
  }
  if (out.name[0] == '\0' || out.ppid < 0 || out.state == 0 || out.threads <= 0) {
    errno= EIO;
    return false;
  }
  return true;
}

// 解析 /proc/stat 的 btime 行，得到系统启动时刻（Unix epoch 秒）。
static bool
linux_boot_time (double& out) {
  std::string text;
  if (!read_small_file ("/proc/stat", text)) return false;
  unsigned long long seconds= 0;
  size_t             btime  = text.find ("btime ");
  if (btime == std::string::npos || sscanf (text.c_str () + btime, "btime %llu", &seconds) != 1) {
    errno= EIO;
    return false;
  }
  out= (double) seconds;
  return true;
}

// 解析 /proc/stat 首行 "cpu" 的累计时间（jiffies）：返回 total 与 idle（秒）。
// total = user+nice+system+idle+iowait+irq+softirq+steal；idle 用 idle+iowait。
// 供 cpu-percent 两次采样差值计算占用率。
static bool
linux_system_cpu_times (double& total, double& idle) {
  std::string text;
  if (!read_small_file ("/proc/stat", text)) return false;
  if (text.compare (0, 3, "cpu") != 0) {
    errno= EIO;
    return false;
  }
  unsigned long long fields[10]= {0};
  int n= sscanf (text.c_str () + 3, "%llu %llu %llu %llu %llu %llu %llu %llu %llu %llu", &fields[0], &fields[1],
                 &fields[2], &fields[3], &fields[4], &fields[5], &fields[6], &fields[7], &fields[8], &fields[9]);
  if (n < 4) {
    errno= EIO;
    return false;
  }
  long hz= sysconf (_SC_CLK_TCK);
  if (hz <= 0) {
    errno= EIO;
    return false;
  }
  unsigned long long sum= 0;
  for (int i= 0; i < n; i++)
    sum+= fields[i];
  // fields[3]=idle, fields[4]=iowait（若存在）
  unsigned long long idle_sum= fields[3] + (n > 4 ? fields[4] : 0);
  total                      = (double) sum / (double) hz;
  idle                       = (double) idle_sum / (double) hz;
  return true;
}

// 拼接 /proc/<pid>/<name> 路径。仅供不抛错的辅助函数内部使用。
static std::string
proc_path (s7_int pid, const char* name) {
  return "/proc/" + std::to_string (pid) + "/" + name;
}

// 从 /proc/meminfo 文本提取指定 "Key: <n> kB" 字段（字节数）。
static bool
linux_meminfo_field (const std::string& text, const char* key, uint64_t& out) {
  std::string pattern= std::string (key) + ":";
  size_t      pos    = text.find (pattern);
  if (pos == std::string::npos) return false;
  unsigned long long kib= 0;
  if (sscanf (text.c_str () + pos + pattern.size (), " %llu kB", &kib) != 1) return false;
  out= (uint64_t) kib * 1024;
  return true;
}

// 系统物理内存：total/available/used/free（字节）。available 缺失时回退到 free+ buffers+ cached。
static bool
linux_virtual_memory (uint64_t& total, uint64_t& available, uint64_t& used, uint64_t& free) {
  std::string text;
  if (!read_small_file ("/proc/meminfo", text)) return false;
  uint64_t mem_free= 0, buffers= 0, cached= 0, sreclaimable= 0;
  if (!linux_meminfo_field (text, "MemTotal", total) || !linux_meminfo_field (text, "MemFree", mem_free)) {
    errno= EIO;
    return false;
  }
  free= mem_free;
  used= total - free;
  // MemAvailable 在较新内核才有；缺失时回退 free + buffers + cached + SReclaimable。
  if (!linux_meminfo_field (text, "MemAvailable", available)) {
    linux_meminfo_field (text, "Buffers", buffers);
    linux_meminfo_field (text, "Cached", cached);
    linux_meminfo_field (text, "SReclaimable", sreclaimable);
    available= mem_free + buffers + cached + sreclaimable;
    if (available > total) available= total;
  }
  return true;
}

// 系统交换分区：total/used/free/sin/sout（字节）。/proc/vmstat 的 pswpin/pswpout 单位为页。
static bool
linux_swap_memory (uint64_t& total, uint64_t& used, uint64_t& free, uint64_t& sin, uint64_t& sout) {
  std::string meminfo;
  if (!read_small_file ("/proc/meminfo", meminfo)) return false;
  uint64_t swap_free= 0;
  if (!linux_meminfo_field (meminfo, "SwapTotal", total) || !linux_meminfo_field (meminfo, "SwapFree", swap_free)) {
    errno= EIO;
    return false;
  }
  free= swap_free;
  used= total > free ? total - free : 0;
  // sin/sout 从 /proc/vmstat 的 pswpin/pswpout 读取（单位为页）。
  std::string vmstat;
  tb_size_t   page_size= tb_page_size ();
  if (page_size == 0 || !read_small_file ("/proc/vmstat", vmstat)) {
    sin = 0;
    sout= 0;
  }
  else {
    unsigned long long pswpin= 0, pswpout= 0;
    size_t             pin = vmstat.find ("pswpin ");
    size_t             pout= vmstat.find ("pswpout ");
    if (pin != std::string::npos) sscanf (vmstat.c_str () + pin + 7, "%llu", &pswpin);
    if (pout != std::string::npos) sscanf (vmstat.c_str () + pout + 8, "%llu", &pswpout);
    sin = (uint64_t) pswpin * page_size;
    sout= (uint64_t) pswpout * page_size;
  }
  return true;
}
#endif

#if defined(__APPLE__)
// macOS per-PID 基础信息（proc_pidinfo 的 PROC_PIDTBSDINFO 封装）。
// 失败返回 false 并设置 errno（errno 为 0 时补 ESRCH）。
static bool
mac_bsdinfo (s7_int pid, struct proc_bsdinfo& info) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) {
    errno= ESRCH;
    return false;
  }
  int result= proc_pidinfo ((int) pid, PROC_PIDTBSDINFO, 0, &info, PROC_PIDTBSDINFO_SIZE);
  if (result == PROC_PIDTBSDINFO_SIZE) return true;
  // result == 0 表示该 pid 无信息（进程不存在）→ ESRCH；
  // 0 < result < size 为罕见的截断 → EIO；result < 0 时 errno 已由 libc 设置。
  if (result == 0) errno= ESRCH;
  else if (result > 0) errno= EIO;
  else if (errno == 0) errno= ESRCH;
  return false;
}

// 进程存在性探测：存在、或存在但无权限（EPERM）时返回 true；
// 不存在时返回 false 并设置 errno（未知错误补 ESRCH）。
static bool
mac_pid_exists (s7_int pid) {
  struct proc_bsdinfo info;
  if (mac_bsdinfo (pid, info)) return true;
  // 进程存在但当前用户无权限查询时 proc_pidinfo 报 EPERM。
  return errno == EPERM;
}
#endif

// ---------- 平台 per-PID 数据源 ----------

// CPU 累计时间（秒），user/system 分开，children_* 为已回收子进程的累计值。
// 定义在平台块之前，Linux/macOS/Windows 的 cpu_times 函数共用。
struct cpu_times {
  double user           = 0.0;
  double system         = 0.0;
  double children_user  = 0.0;
  double children_system= 0.0;
};

#if defined(__linux__)
static bool
linux_pid_exists (s7_int pid) {
  if (pid <= 0 || (uint64_t) pid > (std::numeric_limits<pid_t>::max) ()) return false;
  char           path[64];
  tb_file_info_t info;
  snprintf (path, sizeof (path), "/proc/%lld", (long long) pid);
  return tb_file_info (path, &info);
}

static bool
linux_exe (s7_int pid, char* out, size_t out_size) {
  char    path[64];
  ssize_t size;
  snprintf (path, sizeof (path), "/proc/%lld/exe", (long long) pid);
  size= ::readlink (path, out, out_size - 1);
  if (size < 0) return false;
  out[size]= '\0';
  return true;
}

static const char*
linux_status_name (char state) {
  switch (state) {
  case 'R':
    return "running";
  case 'T':
  case 't':
    return "stopped";
  case 'Z':
  case 'X':
    return "zombie";
  case 'I':
    return "idle";
  default:
    return "sleeping"; // S、D（不可中断睡眠）等
  }
}

// /proc/<pid>/stat 中 comm 字段可含空格与括号，须从最后一个 ')' 之后开始数：
// 其后第 0 个字段是 state，starttime 是第 19 个字段（整体第 22 个）。
static bool
linux_start_ticks (s7_int pid, unsigned long long& ticks) {
  char        path[64];
  std::string text;
  snprintf (path, sizeof (path), "/proc/%lld/stat", (long long) pid);
  if (!read_small_file (path, text)) return false;
  size_t close= text.rfind (')');
  if (close == std::string::npos) {
    errno= EIO;
    return false;
  }
  const char* cursor= text.c_str () + close + 1;
  for (int field= 0; field < 19 && *cursor; field++) {
    while (*cursor == ' ')
      cursor++;
    while (*cursor && *cursor != ' ')
      cursor++;
  }
  while (*cursor == ' ')
    cursor++;
  char* end= NULL;
  ticks    = strtoull (cursor, &end, 10);
  if (end == cursor) {
    errno= EIO;
    return false;
  }
  return true;
}

static bool
linux_create_time (s7_int pid, double& out) {
  double             boot = 0.0;
  unsigned long long ticks= 0;
  if (!linux_boot_time (boot) || !linux_start_ticks (pid, ticks)) return false;
  long ticks_per_second= sysconf (_SC_CLK_TCK);
  if (ticks_per_second <= 0) {
    errno= EIO;
    return false;
  }
  out= boot + (double) ticks / (double) ticks_per_second;
  return true;
}

static bool
linux_memory_info (s7_int pid, uint64_t& rss, uint64_t& vms, uint64_t& shared) {
  std::string text;
  if (!read_small_file (proc_path (pid, "statm").c_str (), text)) return false;
  unsigned long long virtual_pages = 0;
  unsigned long long resident_pages= 0;
  unsigned long long shared_pages  = 0;
  if (sscanf (text.c_str (), "%llu %llu %llu", &virtual_pages, &resident_pages, &shared_pages) != 3) {
    errno= EIO;
    return false;
  }
  tb_size_t page_size= tb_page_size ();
  if (page_size == 0) {
    errno= EIO;
    return false;
  }
  vms   = (uint64_t) virtual_pages * (uint64_t) page_size;
  rss   = (uint64_t) resident_pages * (uint64_t) page_size;
  shared= (uint64_t) shared_pages * (uint64_t) page_size;
  return true;
}

// 从 smaps_rollup 提取一个 "Key: <n> kB" 字段；字段缺失或解析失败返回 false。
static bool
linux_smaps_field (const std::string& text, const char* key, uint64_t& out) {
  size_t pos= text.find (key);
  if (pos == std::string::npos) return false;
  unsigned long long kib= 0;
  char               pattern[32];
  snprintf (pattern, sizeof (pattern), "%s %%llu kB", key);
  if (sscanf (text.c_str () + pos, pattern, &kib) != 1) return false;
  out= (uint64_t) kib * 1024;
  return true;
}

// smaps_rollup 不可得（旧内核/无权限）时 pss/private 返回 false，不算错误。
static bool
linux_smaps_rollup (s7_int pid, uint64_t& pss, uint64_t& priv) {
  std::string text;
  if (!read_small_file (proc_path (pid, "smaps_rollup").c_str (), text)) return false;
  uint64_t private_clean= 0;
  uint64_t private_dirty= 0;
  if (!linux_smaps_field (text, "Pss:", pss)) return false;
  if (!linux_smaps_field (text, "Private_Clean:", private_clean) ||
      !linux_smaps_field (text, "Private_Dirty:", private_dirty)) {
    return false;
  }
  priv= private_clean + private_dirty;
  return true;
}

static bool
linux_cpu_times (s7_int pid, cpu_times& out) {
  // /proc/<pid>/stat 的 comm 字段可含空格与括号，须从最后一个 ')' 之后开始数：
  // 其后 utime 第 11、stime 第 12、cutime 第 13、cstime 第 14 个字段。
  std::string text;
  if (!read_small_file (proc_path (pid, "stat").c_str (), text)) return false;
  size_t close= text.rfind (')');
  if (close == std::string::npos) {
    errno= EIO;
    return false;
  }
  const char*        cursor   = text.c_str () + close + 1;
  unsigned long long values[4]= {0, 0, 0, 0};
  for (int field= 0; field < 15; field++) {
    while (*cursor == ' ')
      cursor++;
    if (field >= 11) {
      char* end         = NULL;
      values[field - 11]= strtoull (cursor, &end, 10);
      if (end == cursor) {
        errno= EIO;
        return false;
      }
      cursor= end;
    }
    else {
      while (*cursor && *cursor != ' ')
        cursor++;
    }
  }
  long hz= sysconf (_SC_CLK_TCK);
  if (hz <= 0) {
    errno= EIO;
    return false;
  }
  out.user           = (double) values[0] / (double) hz;
  out.system         = (double) values[1] / (double) hz;
  out.children_user  = (double) values[2] / (double) hz;
  out.children_system= (double) values[3] / (double) hz;
  return true;
}

// 读取 /proc/<pid>/task/<pid>/children 的空格分隔 pid 列表，逐个 cons 进 list。
// 只在读取与解析成功后才分配 s7 对象；失败路径不分配、不抛错，成功时返回结果 list。
static s7_pointer
linux_children (s7_scheme* sc, s7_int pid) {
  std::string path= "/proc/" + std::to_string (pid) + "/task/" + std::to_string (pid) + "/children";
  std::string text;
  if (!read_small_file (path.c_str (), text)) return NULL;
  std::vector<long long> pids;
  const char*            cursor= text.c_str ();
  while (*cursor) {
    while (*cursor == ' ' || *cursor == '\n')
      cursor++;
    if (!*cursor) break;
    char*     end  = NULL;
    long long value= strtoll (cursor, &end, 10);
    if (end == cursor || value <= 0) {
      errno= EIO;
      return NULL;
    }
    pids.push_back (value);
    cursor= end;
  }
  s7_pointer result= s7_nil (sc);
  s7_int     loc   = s7_gc_protect (sc, result);
  for (size_t i= pids.size (); i > 0; i--) {
    s7_pointer value= s7_make_integer (sc, (s7_int) pids[i - 1]);
    s7_int     vloc = s7_gc_protect (sc, value);
    result          = s7_cons (sc, value, result);
    s7_gc_unprotect_at (sc, vloc);
  }
  s7_gc_unprotect_at (sc, loc);
  return result;
}

// 读取 /proc/<pid>/cmdline，按 NUL 分割成参数列表（内核线程的 cmdline 为空）。
// 只在读取与解析成功后才分配 s7 对象；失败路径不分配、不抛错，成功时返回结果 list。
static s7_pointer
linux_cmdline (s7_scheme* sc, s7_int pid) {
  std::string text;
  if (!read_small_file (proc_path (pid, "cmdline").c_str (), text)) return NULL;
  // 先收集每个参数（C 字符串视图，指向 text 内部），成功后再 cons 进 list。
  std::vector<std::pair<size_t, size_t>> args;
  const char*                            base= text.c_str ();
  size_t                                 size= text.size ();
  size_t                                 pos = 0;
  while (pos < size) {
    size_t start= pos;
    while (pos < size && base[pos] != '\0')
      pos++;
    args.emplace_back (start, pos - start);
    if (pos < size) pos++; // 跳过分隔用的 NUL
  }
  // 末尾因 NUL 分隔产生的空段不算一个参数。
  while (!args.empty () && args.back ().second == 0)
    args.pop_back ();
  s7_pointer result= s7_nil (sc);
  s7_int     loc   = s7_gc_protect (sc, result);
  for (size_t i= args.size (); i > 0; i--) {
    s7_pointer value= s7_make_string_with_length (sc, base + args[i - 1].first, args[i - 1].second);
    s7_int     vloc = s7_gc_protect (sc, value);
    result          = s7_cons (sc, value, result);
    s7_gc_unprotect_at (sc, vloc);
  }
  s7_gc_unprotect_at (sc, loc);
  return result;
}

#elif defined(__APPLE__)

static bool
mac_name (s7_int pid, char* out, size_t out_size) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) return false;
  int size= proc_name ((int) pid, out, (uint32_t) out_size);
  if (size <= 0) {
    if (errno == 0) errno= ESRCH;
    return false;
  }
  out[size]= '\0';
  return true;
}

static bool
mac_exe (s7_int pid, char* out, size_t out_size) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) return false;
  int size= proc_pidpath ((int) pid, out, (uint32_t) out_size);
  if (size <= 0) {
    if (errno == 0) errno= ESRCH;
    return false;
  }
  out[size]= '\0';
  return true;
}

// macOS pbi_status 取值（BSD sys/proc.h：SIDL/SRUN/SSLEEP/SSTOP/SZOMB）。
// 不同 SDK 版本的常量序号不同（如 SSLEEP/SSTOP 在新旧 XNU 中互换了 3/4），
// 故当宏可见时直接用宏值，避免硬编码枚举与 SDK 不一致；
// 宏不可见时回退到一组历史默认值。
#if defined(SIDL) && defined(SRUN) && defined(SSTOP) && defined(SSLEEP) && defined(SZOMB)
enum : uint32_t {
  kMacStatusIdle    = SIDL,
  kMacStatusRunning = SRUN,
  kMacStatusStopped = SSTOP,
  kMacStatusSleeping= SSLEEP,
  kMacStatusZombie  = SZOMB
};
#else
enum : uint32_t {
  kMacStatusIdle    = 1,
  kMacStatusRunning = 2,
  kMacStatusStopped = 3,
  kMacStatusSleeping= 4,
  kMacStatusZombie  = 5
};
#endif

static const char*
mac_status_name (uint32_t status) {
  switch (status) {
  case kMacStatusIdle:
    return "idle";
  case kMacStatusRunning:
    return "running";
  case kMacStatusStopped:
    return "stopped";
  case kMacStatusZombie:
    return "zombie";
  default:
    return "sleeping";
  }
}

static bool
mac_taskinfo (s7_int pid, struct proc_taskinfo& info) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) {
    errno= ESRCH;
    return false;
  }
  int result= proc_pidinfo ((int) pid, PROC_PIDTASKINFO, 0, &info, PROC_PIDTASKINFO_SIZE);
  if (result == PROC_PIDTASKINFO_SIZE) return true;
  if (result == 0) errno= ESRCH;
  else if (result > 0) errno= EIO;
  else if (errno == 0) errno= ESRCH;
  return false;
}

static bool
mac_cpu_times (s7_int pid, cpu_times& out) {
  struct proc_taskinfo info;
  if (!mac_taskinfo (pid, info)) return false;
  // Mach 时间单位为纳秒；macOS 不提供已回收子进程的累计 CPU 时间，置 0。
  out.user  = (double) info.pti_total_user / 1e9;
  out.system= (double) info.pti_total_system / 1e9;
  return true;
}

// 系统级 CPU 累计时间（秒）：通过 host_statistics(HOST_CPU_LOAD_INFO) 取四个状态
// 的 tick 计数。total = user+nice+system+idle；idle 单独返回。供 cpu-percent 采样。
static bool
mac_system_cpu_times (double& total, double& idle) {
  host_cpu_load_info_data_t load;
  mach_msg_type_number_t    count= HOST_CPU_LOAD_INFO_COUNT;
  natural_t                 mib  = HOST_CPU_LOAD_INFO;
  kern_return_t             kr   = host_statistics (mach_host_self (), mib, (host_info_t) &load, &count);
  if (kr != KERN_SUCCESS || count != HOST_CPU_LOAD_INFO_COUNT) {
    errno= EIO;
    return false;
  }
  // 旧内核以 tick (CLK_TCK) 为单位；用 sysconf(_SC_CLK_TCK) 换算。
  long hz= sysconf (_SC_CLK_TCK);
  if (hz <= 0) hz= 100;
  unsigned long long user = load.cpu_ticks[CPU_STATE_USER];
  unsigned long long nice = load.cpu_ticks[CPU_STATE_NICE];
  unsigned long long sys  = load.cpu_ticks[CPU_STATE_SYSTEM];
  unsigned long long idlet= load.cpu_ticks[CPU_STATE_IDLE];
  total                   = (double) (user + nice + sys + idlet) / (double) hz;
  idle                    = (double) idlet / (double) hz;
  return true;
}

// 系统物理内存：total/available/used/free（字节）。total 取 hw.memsize；
// 通过 host_statistics64(HOST_VM_INFO64) 取各页计数，按 psutil 方式计算。
static bool
mac_virtual_memory (uint64_t& total, uint64_t& available, uint64_t& used, uint64_t& free_bytes) {
  // total = hw.memsize
  int      mib0[2]= {CTL_HW, HW_MEMSIZE};
  uint64_t mem    = 0;
  size_t   size0  = sizeof (mem);
  if (sysctl (mib0, 2, &mem, &size0, NULL, 0) != 0 || size0 != sizeof (mem)) {
    errno= EIO;
    return false;
  }
  vm_statistics64_data_t vm;
  mach_msg_type_number_t count= HOST_VM_INFO64_COUNT;
  natural_t              mib  = HOST_VM_INFO64;
  kern_return_t          kr   = host_statistics64 (mach_host_self (), mib, (host_info_t) &vm, &count);
  if (kr != KERN_SUCCESS || count != HOST_VM_INFO64_COUNT) {
    errno= EIO;
    return false;
  }
  long page_size= sysconf (_SC_PAGESIZE);
  if (page_size <= 0) {
    errno= EIO;
    return false;
  }
  uint64_t ps        = (uint64_t) page_size;
  uint64_t free_p    = (uint64_t) vm.free_count;
  uint64_t inactive_p= (uint64_t) vm.inactive_count;
  uint64_t active_p  = (uint64_t) vm.active_count;
  uint64_t wire_p    = (uint64_t) vm.wire_count;
  uint64_t spec_p    = (uint64_t) vm.speculative_count;
  uint64_t purge_p   = (uint64_t) vm.purgeable_count;
  // psutil: available = free + speculative + purgeable + inactive; used = active + wired
  uint64_t avail= (free_p + spec_p + purge_p + inactive_p) * ps;
  uint64_t usedd= (active_p + wire_p) * ps;
  if (avail > mem) avail= mem;
  total     = mem;
  free_bytes= free_p * ps;
  available = avail;
  used      = usedd;
  return true;
}

// 系统交换分区：total/used/free（字节）。通过 sysctl vm.swapusage 取 xsw_usage；
// macOS 不暴露累计换入/换出字节数，sin/sout 返回 0。
struct mac_xsw_usage {
  uint64_t xsu_total;
  uint64_t xsu_avail;
  uint64_t xsu_used;
  uint32_t xsu_pagesize;
  uint8_t  xsu_encrypted;
};
static bool
mac_swap_memory (uint64_t& total, uint64_t& used, uint64_t& free, uint64_t& sin, uint64_t& sout) {
  int                  mib[2]= {CTL_VM, VM_SWAPUSAGE};
  struct mac_xsw_usage swap;
  size_t               size= sizeof (swap);
  if (sysctl (mib, 2, &swap, &size, NULL, 0) != 0) {
    errno= EIO;
    return false;
  }
  total= swap.xsu_total;
  free = swap.xsu_avail;
  used = swap.xsu_used;
  sin  = 0;
  sout = 0;
  return true;
}

// 枚举全部 pid，逐个查 ppid 后只把命中项 cons 进结果；枚举失败时返回 NULL 并保留 errno。
// std::vector 仅存在于本辅助函数内，本函数不调用 s7_error；
// 调用方在抛错前不得持有本函数返回后的堆对象。
static s7_pointer
mac_children (s7_scheme* sc, s7_int pid) {
  int bytes= proc_listpids (PROC_ALL_PIDS, 0, NULL, 0);
  if (bytes <= 0) return NULL;
  std::vector<pid_t> pids ((size_t) bytes / sizeof (pid_t) + 32);
  bytes= proc_listpids (PROC_ALL_PIDS, 0, pids.data (), (int) (pids.size () * sizeof (pid_t)));
  if (bytes <= 0) return NULL;
  size_t     count = (size_t) bytes / sizeof (pid_t);
  s7_pointer result= s7_nil (sc);
  s7_int     loc   = s7_gc_protect (sc, result);
  for (size_t i= 0; i < count; i++) {
    if (pids[i] <= 0) continue;
    struct proc_bsdinfo info;
    if (!mac_bsdinfo ((s7_int) pids[i], info) || info.pbi_ppid != (uint32_t) pid) continue;
    s7_pointer value= s7_make_integer (sc, (s7_int) pids[i]);
    s7_int     vloc = s7_gc_protect (sc, value);
    result          = s7_cons (sc, value, result);
    s7_gc_unprotect_at (sc, vloc);
  }
  s7_gc_unprotect_at (sc, loc);
  return result;
}

// 通过 KERN_PROCARGS2 读取进程命令行（psutil 的解析方式）：
// 缓冲区布局为 [int nargs][exe path\0...][\0 填充][arg0\0][arg1\0]...。
// EINVAL 表示进程不存在或无权限（与 psutil 一致，按存在性区分二者）。
// 只在读取与解析成功后才分配 s7 对象；失败返回 NULL 并保留 errno。
static s7_pointer
mac_cmdline (s7_scheme* sc, s7_int pid) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) {
    errno= ESRCH;
    return NULL;
  }
  int    mib0[2]= {CTL_KERN, KERN_ARGMAX};
  int    argmax = 0;
  size_t size0  = sizeof (argmax);
  if (sysctl (mib0, 2, &argmax, &size0, NULL, 0) != 0 || argmax <= 0) return NULL;
  std::vector<char> buffer (argmax);
  int               mib1[3]= {CTL_KERN, KERN_PROCARGS2, (int) pid};
  size_t            size1  = (size_t) argmax;
  if (sysctl (mib1, 3, buffer.data (), &size1, NULL, 0) != 0) {
    if (errno == 0) errno= EINVAL;
    return NULL;
  }
  if (size1 < sizeof (int)) {
    errno= EIO;
    return NULL;
  }
  int   nargs= 0;
  char* base = buffer.data ();
  char* end  = base + size1;
  memcpy (&nargs, base, sizeof (int));
  char* cursor= base + sizeof (int);
  if (cursor >= end) {
    errno= EIO;
    return NULL;
  }
  // 跳过 exe 路径与随后的 NUL 填充，定位到第一个参数。
  size_t pathlen= strnlen (cursor, (size_t) (end - cursor));
  cursor+= pathlen;
  if (cursor < end) cursor++;
  while (cursor < end && *cursor == '\0')
    cursor++;
  // 先收集参数区间，成功后再 cons 进 list。
  std::vector<std::pair<const char*, size_t>> args;
  char*                                       curr= cursor;
  while (cursor < end && nargs > 0) {
    if (*cursor == '\0') {
      args.emplace_back (curr, (size_t) (cursor - curr));
      cursor++;
      curr= cursor;
      nargs--;
    }
    else {
      cursor++;
    }
  }
  s7_pointer result= s7_nil (sc);
  s7_int     loc   = s7_gc_protect (sc, result);
  for (size_t i= args.size (); i > 0; i--) {
    s7_pointer value= s7_make_string_with_length (sc, args[i - 1].first, args[i - 1].second);
    s7_int     vloc = s7_gc_protect (sc, value);
    result          = s7_cons (sc, value, result);
    s7_gc_unprotect_at (sc, vloc);
  }
  s7_gc_unprotect_at (sc, loc);
  return result;
}

#elif defined(_WIN32)

static bool
win_pid_exists (s7_int pid) {
  if (pid <= 0 || (uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) return false;
  unsigned long last_error= ERROR_SUCCESS;
  HANDLE        process   = (HANDLE) win_open (pid, last_error);
  if (!process) {
    // 句柄打不开但被拒绝访问，说明进程存在。
    return last_error == ERROR_ACCESS_DENIED;
  }
  DWORD code= 0;
  BOOL  ok  = GetExitCodeProcess (process, &code);
  CloseHandle (process);
  if (!ok) return true;
  // 进程退出后句柄仍可能打开，须用退出码区分（STILL_ACTIVE 表示仍在运行）。
  return code == STILL_ACTIVE;
}

// 镜像路径写入调用方缓冲（UTF-8）。宽字符缓冲放在堆上：64KB 栈缓冲会挤压错误路径栈余量。
static bool
win_image_path (s7_int pid, char* out, size_t out_size, unsigned long& last_error) {
  HANDLE process= (HANDLE) win_open (pid, last_error);
  if (!process) return false;
  std::vector<wchar_t> buffer (32768);
  DWORD                size= (DWORD) buffer.size ();
  BOOL                 ok  = QueryFullProcessImageNameW (process, 0, buffer.data (), &size);
  if (!ok) {
    last_error= GetLastError ();
    CloseHandle (process);
    return false;
  }
  CloseHandle (process);
  const wchar_t* wide  = buffer.data ();
  int            length= WideCharToMultiByte (CP_UTF8, 0, wide, (int) size, NULL, 0, NULL, NULL);
  if (length <= 0 || (size_t) length >= out_size) {
    last_error= ERROR_INSUFFICIENT_BUFFER;
    return false;
  }
  WideCharToMultiByte (CP_UTF8, 0, wide, (int) size, out, length, NULL, NULL);
  out[length]= '\0';
  return true;
}

// name 与 exe 在 Windows 上共用同一份镜像路径查询：basename 决定是否只返回文件名。
// 本函数不持有带析构的局部对象；路径缓冲用 malloc 而非栈（32KB 栈缓冲过大会挤压错误路径栈余量），
// 并在抛错前先 free，保证 longjmp 路径既不堆损坏也不泄漏。
static s7_pointer
win_image_glue (s7_scheme* sc, s7_int pid, const char* operation, bool basename) {
  const size_t  capacity  = 32768;
  char*         path      = (char*) malloc (capacity);
  unsigned long last_error= ERROR_SUCCESS;
  if (!path) return windows_error (sc, operation, pid, ERROR_OUTOFMEMORY);
  if (!win_image_path (pid, path, capacity, last_error)) {
    free (path);
    return windows_error (sc, operation, pid, last_error);
  }
  const char* result= path;
  if (basename) {
    for (const char* cursor= path; *cursor; cursor++) {
      if (*cursor == '\\' || *cursor == '/') result= cursor + 1;
    }
  }
  s7_pointer value= s7_make_string (sc, result);
  free (path);
  return value;
}

static bool
win_ppid (s7_int pid, unsigned long& ppid) {
  HANDLE snapshot= CreateToolhelp32Snapshot (TH32CS_SNAPPROCESS, 0);
  if (snapshot == INVALID_HANDLE_VALUE) return false;
  PROCESSENTRY32W entry;
  entry.dwSize= sizeof (entry);
  bool found  = false;
  if (Process32FirstW (snapshot, &entry)) {
    do {
      if (entry.th32ProcessID == (DWORD) pid) {
        ppid = entry.th32ParentProcessID;
        found= true;
        break;
      }
      entry.dwSize= sizeof (entry);
    } while (Process32NextW (snapshot, &entry));
  }
  CloseHandle (snapshot);
  return found;
}

static bool
win_create_time (s7_int pid, double& out, unsigned long& last_error) {
  HANDLE process= (HANDLE) win_open (pid, last_error);
  if (!process) return false;
  FILETIME creation= {};
  FILETIME exit    = {};
  FILETIME kernel  = {};
  FILETIME user    = {};
  BOOL     ok      = GetProcessTimes (process, &creation, &exit, &kernel, &user);
  if (!ok) last_error= GetLastError ();
  CloseHandle (process);
  if (!ok) return false;
  // FILETIME 为 100ns 间隔，起点 1601-01-01；减去到 Unix epoch 的偏移。
  uint64_t ticks= ((uint64_t) creation.dwHighDateTime << 32) | (uint64_t) creation.dwLowDateTime;
  if (ticks < 116444736000000000ULL) {
    last_error= ERROR_INVALID_PARAMETER;
    return false;
  }
  out= (double) (ticks - 116444736000000000ULL) / 10000000.0;
  return true;
}

// FILETIME（100ns 间隔）转秒。
static double
filetime_seconds (const FILETIME& ft) {
  uint64_t ticks= ((uint64_t) ft.dwHighDateTime << 32) | (uint64_t) ft.dwLowDateTime;
  return (double) ticks / 10000000.0;
}

static bool
win_cpu_times (s7_int pid, cpu_times& out, unsigned long& last_error) {
  HANDLE process= (HANDLE) win_open (pid, last_error);
  if (!process) return false;
  FILETIME creation= {};
  FILETIME exit    = {};
  FILETIME kernel  = {};
  FILETIME user    = {};
  BOOL     ok      = GetProcessTimes (process, &creation, &exit, &kernel, &user);
  if (!ok) last_error= GetLastError ();
  CloseHandle (process);
  if (!ok) return false;
  // Windows 不提供已回收子进程的累计 CPU 时间，children_* 置 0。
  out.user  = filetime_seconds (user);
  out.system= filetime_seconds (kernel);
  return true;
}

// 系统级 CPU 累计时间（秒）：GetSystemTimes 返回 idle/kernel/user 三个 FILETIME。
// total = idle + kernel + user（kernel 已含 idle，按 psutil 取 total=idle+kernel+user）。
// 供 cpu-percent 采样差值。
static bool
win_system_cpu_times (double& total, double& idle) {
  FILETIME idle_ft= {}, kernel_ft= {}, user_ft= {};
  if (!GetSystemTimes (&idle_ft, &kernel_ft, &user_ft)) return false;
  double idled= filetime_seconds (idle_ft);
  double kern = filetime_seconds (kernel_ft);
  double userd= filetime_seconds (user_ft);
  total       = idled + kern + userd;
  idle        = idled;
  return true;
}

// 系统物理内存：total/available/used/free（字节）。GlobalMemoryStatusEx；
// Windows 上 available 与 free 同义（与 psutil 一致）。
static bool
win_virtual_memory (uint64_t& total, uint64_t& available, uint64_t& used, uint64_t& free_bytes) {
  MEMORYSTATUSEX stat= {};
  stat.dwLength      = sizeof (stat);
  if (!GlobalMemoryStatusEx (&stat)) return false;
  total     = stat.ullTotalPhys;
  available = stat.ullAvailPhys;
  free_bytes= stat.ullAvailPhys;
  used      = total > available ? total - available : 0;
  return true;
}

// 系统交换分区：total/used/free（字节）。psutil 的 Windows 实现：
// total = (CommitLimit - TotalPhysical) * page；used = CommitTotal*page - physical_used；
// free = total - used。sin/sout 在 Windows 上恒为 0。
static bool
win_swap_memory (uint64_t& total, uint64_t& used, uint64_t& free, uint64_t& sin, uint64_t& sout) {
  PERFORMANCE_INFORMATION perf= {};
  perf.cb                     = sizeof (perf);
  if (!GetPerformanceInfo (&perf, sizeof (perf))) return false;
  uint64_t page        = (uint64_t) perf.PageSize;
  uint64_t commit_limit= (uint64_t) perf.CommitLimit * page;
  uint64_t commit_total= (uint64_t) perf.CommitTotal * page;
  uint64_t physical    = (uint64_t) perf.PhysicalTotal * page;
  // TotalPhysical 可能为 0（受限会话），回退到 GlobalMemoryStatusEx。
  if (physical == 0) {
    MEMORYSTATUSEX stat= {};
    stat.dwLength      = sizeof (stat);
    if (!GlobalMemoryStatusEx (&stat)) return false;
    physical= stat.ullTotalPhys;
  }
  total              = commit_limit > physical ? commit_limit - physical : 0;
  uint64_t total_used= commit_total > physical ? commit_total - physical : 0;
  used               = total_used > total ? total : total_used;
  free               = total > used ? total - used : 0;
  sin                = 0;
  sout               = 0;
  return true;
}

// NtQueryInformationProcess 动态解析：避免链接 ntdll.lib，且仅本函数需要。
// typedef 名字使用本地化别名，避免与 winternl.h 中可能存在的声明冲突。
typedef LONG (NTAPI* pfn_NtQueryInformationProcess) (HANDLE, ULONG, PVOID, ULONG, PULONG);

// 通过 PEB 读取进程命令行并解析为 UTF-8 字符串 list。
// 受限进程（提权/跨用户）无法读取 PEB 时返回 NULL 并设置 last_error 为权限不足；
// 仅在成功解析后才分配 s7 对象，失败路径不分配、不抛错。
static s7_pointer
win_cmdline (s7_scheme* sc, s7_int pid, unsigned long& last_error) {
  last_error= ERROR_SUCCESS;
  if (pid <= 0 || (uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) {
    last_error= ERROR_INVALID_PARAMETER;
    return NULL;
  }
  HANDLE process= OpenProcess (PROCESS_QUERY_INFORMATION | PROCESS_VM_READ, FALSE, (DWORD) pid);
  if (!process) {
    last_error= GetLastError ();
    return NULL;
  }
  HMODULE ntdll= GetModuleHandleW (L"ntdll.dll");
  if (!ntdll) {
    last_error= GetLastError ();
    CloseHandle (process);
    return NULL;
  }
  auto NtQueryInformationProcess= (pfn_NtQueryInformationProcess) GetProcAddress (ntdll, "NtQueryInformationProcess");
  if (!NtQueryInformationProcess) {
    last_error= ERROR_PROC_NOT_FOUND;
    CloseHandle (process);
    return NULL;
  }
  PROCESS_BASIC_INFORMATION pbi          = {};
  ULONG                     return_length= 0;
  LONG status= NtQueryInformationProcess (process, ProcessBasicInformation, &pbi, sizeof (pbi), &return_length);
  if (status < 0) {
    last_error= GetLastError ();
    CloseHandle (process);
    return NULL;
  }
  PEB    peb = {};
  SIZE_T read= 0;
  if (!ReadProcessMemory (process, pbi.PebBaseAddress, &peb, sizeof (peb), &read)) {
    last_error= GetLastError ();
    CloseHandle (process);
    return NULL;
  }
  RTL_USER_PROCESS_PARAMETERS params= {};
  if (!ReadProcessMemory (process, peb.ProcessParameters, &params, sizeof (params), &read)) {
    last_error= GetLastError ();
    CloseHandle (process);
    return NULL;
  }
  // CommandLine.Length 为字节数（不含 NUL）。缓冲区放在堆上避免栈溢出。
  USHORT bytes= params.CommandLine.Length;
  if (bytes == 0) {
    CloseHandle (process);
    return s7_nil (sc);
  }
  std::vector<wchar_t> wide (bytes / sizeof (wchar_t) + 1);
  if (!ReadProcessMemory (process, params.CommandLine.Buffer, wide.data (), bytes, &read)) {
    last_error= GetLastError ();
    CloseHandle (process);
    return NULL;
  }
  CloseHandle (process);
  wide[bytes / sizeof (wchar_t)]= L'\0';
  int     argc                  = 0;
  LPWSTR* argv                  = CommandLineToArgvW (wide.data (), &argc);
  if (!argv) {
    last_error= GetLastError ();
    return NULL;
  }
  // 每个 argv 转 UTF-8。std::string 仅在本辅助函数内（不调用 s7_error）。
  std::vector<std::string> utf8_args;
  utf8_args.reserve (argc);
  for (int i= 0; i < argc; i++) {
    int len= WideCharToMultiByte (CP_UTF8, 0, argv[i], -1, NULL, 0, NULL, NULL);
    if (len <= 0) {
      LocalFree (argv);
      last_error= GetLastError ();
      return NULL;
    }
    std::string s (len, '\0');
    WideCharToMultiByte (CP_UTF8, 0, argv[i], -1, &s[0], len, NULL, NULL);
    if (len > 0) s.resize (len - 1); // 去掉结尾 NUL
    utf8_args.push_back (std::move (s));
  }
  LocalFree (argv);
  s7_pointer result= s7_nil (sc);
  s7_int     loc   = s7_gc_protect (sc, result);
  for (int i= (int) utf8_args.size () - 1; i >= 0; i--) {
    s7_pointer value= s7_make_string (sc, utf8_args[i].c_str ());
    s7_int     vloc = s7_gc_protect (sc, value);
    result          = s7_cons (sc, value, result);
    s7_gc_unprotect_at (sc, vloc);
  }
  s7_gc_unprotect_at (sc, loc);
  return result;
}
#endif

// 统一状态符号（对齐 psutil 语义）：running / sleeping / stopped / zombie / idle。
static s7_pointer
status_symbol (s7_scheme* sc, const char* name) {
  return s7_make_symbol (sc, name);
}

// ---------- glue ----------

static s7_pointer
f_boot_time (s7_scheme* sc, s7_pointer args) {
  double boot_time= 0.0;

#if defined(__linux__)
  if (!linux_boot_time (boot_time)) return system_error (sc, "boot-time");
#elif defined(__APPLE__)
  int            mib[2]= {CTL_KERN, KERN_BOOTTIME};
  struct timeval value;
  size_t         size= sizeof (value);
  if (sysctl (mib, 2, &value, &size, NULL, 0) != 0 || size != sizeof (value)) {
    return system_error (sc, "boot-time");
  }
  boot_time= (double) value.tv_sec + (double) value.tv_usec / 1000000.0;
#elif defined(_WIN32)
  std::time_t now= std::time (NULL);
  if (now == (std::time_t) -1) return system_error (sc, "boot-time");
  boot_time= (double) now - (double) GetTickCount64 () / 1000.0;
#else
  return system_error (sc, "boot-time is unsupported on this platform");
#endif

  return s7_make_real (sc, boot_time);
}

// CPU 逻辑核数：tb_cpu_count() 跨平台；不可得返回 #f（对齐 psutil cpu_count() 返 None）。
static s7_pointer
f_cpu_count (s7_scheme* sc, s7_pointer args) {
  tb_size_t count= tb_cpu_count ();
  if (count == 0) return s7_make_boolean (sc, false);
  return s7_make_integer (sc, (s7_int) count);
}

// 系统级 CPU 累计时间（秒）：返回 (total idle)，供 cpu-percent 两次采样差值计算。
static s7_pointer
f_system_cpu_times (s7_scheme* sc, s7_pointer args) {
  double total= 0.0, idle= 0.0;
#if defined(__linux__)
  if (!linux_system_cpu_times (total, idle)) return system_error (sc, "cpu-times");
#elif defined(__APPLE__)
  if (!mac_system_cpu_times (total, idle)) return system_error (sc, "cpu-times");
#elif defined(_WIN32)
  if (!win_system_cpu_times (total, idle)) return system_error (sc, "cpu-times");
#else
  return system_error (sc, "cpu-times is unsupported on this platform");
#endif
  s7_pointer t     = s7_make_real (sc, total);
  s7_pointer i     = s7_make_real (sc, idle);
  s7_int     lt    = s7_gc_protect (sc, t);
  s7_int     li    = s7_gc_protect (sc, i);
  s7_pointer result= s7_list (sc, 2, t, i);
  s7_gc_unprotect_at (sc, li);
  s7_gc_unprotect_at (sc, lt);
  return result;
}

// 系统物理内存：返回 (total available used free) 字节；percent 由 Scheme 侧算。
static s7_pointer
f_virtual_memory (s7_scheme* sc, s7_pointer args) {
  uint64_t total= 0, available= 0, used= 0, free= 0;
#if defined(__linux__)
  if (!linux_virtual_memory (total, available, used, free)) return system_error (sc, "virtual-memory");
#elif defined(__APPLE__)
  if (!mac_virtual_memory (total, available, used, free)) return system_error (sc, "virtual-memory");
#elif defined(_WIN32)
  if (!win_virtual_memory (total, available, used, free)) return system_error (sc, "virtual-memory");
#else
  return system_error (sc, "virtual-memory is unsupported on this platform");
#endif
  s7_pointer v[4];
  s7_int     l[4];
  v[0]= s7_make_integer (sc, (s7_int) total);
  v[1]= s7_make_integer (sc, (s7_int) available);
  v[2]= s7_make_integer (sc, (s7_int) used);
  v[3]= s7_make_integer (sc, (s7_int) free);
  for (int k= 0; k < 4; k++)
    l[k]= s7_gc_protect (sc, v[k]);
  s7_pointer result= s7_list (sc, 4, v[0], v[1], v[2], v[3]);
  for (int k= 3; k >= 0; k--)
    s7_gc_unprotect_at (sc, l[k]);
  return result;
}

// 系统交换分区：返回 (total used free sin sout) 字节；percent 由 Scheme 侧算。
static s7_pointer
f_swap_memory (s7_scheme* sc, s7_pointer args) {
  uint64_t total= 0, used= 0, free= 0, sin= 0, sout= 0;
#if defined(__linux__)
  if (!linux_swap_memory (total, used, free, sin, sout)) return system_error (sc, "swap-memory");
#elif defined(__APPLE__)
  if (!mac_swap_memory (total, used, free, sin, sout)) return system_error (sc, "swap-memory");
#elif defined(_WIN32)
  if (!win_swap_memory (total, used, free, sin, sout)) return system_error (sc, "swap-memory");
#else
  return system_error (sc, "swap-memory is unsupported on this platform");
#endif
  s7_pointer v[5];
  s7_int     l[5];
  v[0]= s7_make_integer (sc, (s7_int) total);
  v[1]= s7_make_integer (sc, (s7_int) used);
  v[2]= s7_make_integer (sc, (s7_int) free);
  v[3]= s7_make_integer (sc, (s7_int) sin);
  v[4]= s7_make_integer (sc, (s7_int) sout);
  for (int k= 0; k < 5; k++)
    l[k]= s7_gc_protect (sc, v[k]);
  s7_pointer result= s7_list (sc, 5, v[0], v[1], v[2], v[3], v[4]);
  for (int k= 4; k >= 0; k--)
    s7_gc_unprotect_at (sc, l[k]);
  return result;
}

// 磁盘使用信息：返回 (total used free) 字节；percent 由 Scheme 侧算。
// path 为路径字符串；非法类型报 type-error，不可访问报 os-error。
static s7_pointer
f_disk_usage (s7_scheme* sc, s7_pointer args) {
  if (s7_is_null (sc, args)) {
    return s7_error (sc, s7_make_symbol (sc, "type-error"),
                     s7_list (sc, 1, s7_make_string (sc, "disk-usage: path must be a string")));
  }
  s7_pointer path_arg= s7_car (args);
  if (!s7_is_string (path_arg)) {
    char message[128];
    snprintf (message, sizeof (message), "disk-usage: path must be a string");
    return s7_error (sc, s7_make_symbol (sc, "type-error"), s7_list (sc, 2, s7_make_string (sc, message), path_arg));
  }
  const char* path = s7_string (path_arg);
  uint64_t    total= 0, used= 0, free= 0;
#if defined(__linux__) || defined(__APPLE__)
  struct statvfs stat;
  if (statvfs (path, &stat) != 0) {
    return system_error (sc, "disk-usage");
  }
  total= (uint64_t) stat.f_blocks * (uint64_t) stat.f_frsize;
  free = (uint64_t) stat.f_bavail * (uint64_t) stat.f_frsize;
  used = total > free ? total - free : 0;
#elif defined(_WIN32)
  // 路径转宽字符。
  int wlen= MultiByteToWideChar (CP_UTF8, 0, path, -1, NULL, 0);
  if (wlen <= 0) return system_error (sc, "disk-usage");
  std::vector<wchar_t> wpath (wlen);
  MultiByteToWideChar (CP_UTF8, 0, path, -1, wpath.data (), wlen);
  // 去末尾分隔符与文件名：GetDiskFreeSpaceExW 接受驱动器根或目录路径，
  // 传入完整文件路径会失败，故截到最后一个分隔符取父目录。
  while (wlen > 1 && (wpath[wlen - 2] == L'\\' || wpath[wlen - 2] == L'/')) {
    wpath[wlen - 2]= L'\0';
    wlen--;
  }
  int last_sep= -1;
  for (int i= wlen - 2; i >= 0; i--) {
    if (wpath[i] == L'\\' || wpath[i] == L'/') {
      last_sep= i;
      break;
    }
  }
  if (last_sep > 0) wpath[last_sep]= L'\0';
  else if (last_sep == 0) wpath[1]= L'\0';
  ULARGE_INTEGER free_caller= {}, total_bytes= {}, free_bytes= {};
  if (!GetDiskFreeSpaceExW (wpath.data (), &free_caller, &total_bytes, &free_bytes)) {
    return system_error (sc, "disk-usage");
  }
  total= total_bytes.QuadPart;
  free = free_caller.QuadPart;
  used = total > free ? total - free : 0;
#else
  return system_error (sc, "disk-usage is unsupported on this platform");
#endif
  s7_pointer v[3];
  s7_int     l[3];
  v[0]= s7_make_integer (sc, (s7_int) total);
  v[1]= s7_make_integer (sc, (s7_int) used);
  v[2]= s7_make_integer (sc, (s7_int) free);
  for (int k= 0; k < 3; k++)
    l[k]= s7_gc_protect (sc, v[k]);
  s7_pointer result= s7_list (sc, 3, v[0], v[1], v[2]);
  for (int k= 2; k >= 0; k--)
    s7_gc_unprotect_at (sc, l[k]);
  return result;
}

static s7_pointer
f_pid_exists (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= pid_argument (sc, args, "pid-exists?", pid);
  if (err) return err;
#if defined(__linux__)
  return s7_make_boolean (sc, linux_pid_exists (pid));
#elif defined(__APPLE__)
  return s7_make_boolean (sc, mac_pid_exists (pid));
#elif defined(_WIN32)
  return s7_make_boolean (sc, win_pid_exists (pid));
#else
  return s7_make_boolean (sc, false);
#endif
}

static s7_pointer
f_process_name (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-name", pid);
  if (err) return err;
#if defined(__linux__)
  linux_proc_status status;
  if (!read_linux_proc_status (pid, status)) return errno_error (sc, "process-name", pid, errno);
  return s7_make_string (sc, status.name);
#elif defined(__APPLE__)
  char name[2 * MAXCOMLEN + 2];
  if (!mac_name (pid, name, sizeof (name))) return errno_error (sc, "process-name", pid, errno);
  return s7_make_string (sc, name);
#elif defined(_WIN32)
  return win_image_glue (sc, pid, "process-name", true);
#else
  return error (sc, "os-error", "process-name is unsupported on this platform", pid);
#endif
}

static s7_pointer
f_process_exe (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-exe", pid);
  if (err) return err;
#if defined(__linux__)
  char path[4096];
  if (!linux_exe (pid, path, sizeof (path))) return errno_error (sc, "process-exe", pid, errno);
  return s7_make_string (sc, path);
#elif defined(__APPLE__)
  char path[PROC_PIDPATHINFO_MAXSIZE];
  if (!mac_exe (pid, path, sizeof (path))) return errno_error (sc, "process-exe", pid, errno);
  return s7_make_string (sc, path);
#elif defined(_WIN32)
  return win_image_glue (sc, pid, "process-exe", false);
#else
  return error (sc, "os-error", "process-exe is unsupported on this platform", pid);
#endif
}

static s7_pointer
f_process_ppid (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-ppid", pid);
  if (err) return err;
#if defined(__linux__)
  linux_proc_status status;
  if (!read_linux_proc_status (pid, status)) return errno_error (sc, "process-ppid", pid, errno);
  return s7_make_integer (sc, (s7_int) status.ppid);
#elif defined(__APPLE__)
  struct proc_bsdinfo info;
  if (!mac_bsdinfo (pid, info)) return errno_error (sc, "process-ppid", pid, errno);
  return s7_make_integer (sc, (s7_int) info.pbi_ppid);
#elif defined(_WIN32)
  unsigned long ppid= 0;
  if (!win_ppid (pid, ppid)) return error (sc, "process-not-found-error", "process-ppid", pid);
  return s7_make_integer (sc, (s7_int) ppid);
#else
  return error (sc, "os-error", "process-ppid is unsupported on this platform", pid);
#endif
}

static s7_pointer
f_process_create_time (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-create-time", pid);
  if (err) return err;
  double seconds= 0.0;
#if defined(__linux__)
  if (!linux_create_time (pid, seconds)) return errno_error (sc, "process-create-time", pid, errno);
#elif defined(__APPLE__)
  struct proc_bsdinfo info;
  if (!mac_bsdinfo (pid, info)) return errno_error (sc, "process-create-time", pid, errno);
  seconds= (double) info.pbi_start_tvsec + (double) info.pbi_start_tvusec / 1000000.0;
#elif defined(_WIN32)
  unsigned long last_error= ERROR_SUCCESS;
  if (!win_create_time (pid, seconds, last_error)) return windows_error (sc, "process-create-time", pid, last_error);
#else
  return error (sc, "os-error", "process-create-time is unsupported on this platform", pid);
#endif
  return s7_make_real (sc, seconds);
}

static s7_pointer
f_process_status (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-status", pid);
  if (err) return err;
#if defined(__linux__)
  linux_proc_status status;
  if (!read_linux_proc_status (pid, status)) return errno_error (sc, "process-status", pid, errno);
  return status_symbol (sc, linux_status_name (status.state));
#elif defined(__APPLE__)
  struct proc_bsdinfo info;
  if (!mac_bsdinfo (pid, info)) return errno_error (sc, "process-status", pid, errno);
  return status_symbol (sc, mac_status_name (info.pbi_status));
#elif defined(_WIN32)
  // Windows 无僵尸进程与作业控制，进程存在即视为 running。
  if (!win_pid_exists (pid)) return error (sc, "process-not-found-error", "process-status", pid);
  return status_symbol (sc, "running");
#else
  return error (sc, "os-error", "process-status is unsupported on this platform", pid);
#endif
}

static s7_pointer
f_process_cpu_times (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-cpu-times", pid);
  if (err) return err;
  cpu_times times;
#if defined(__linux__)
  if (pid > std::numeric_limits<pid_t>::max ()) {
    return error (sc, "process-not-found-error", "process-cpu-times", pid);
  }
  if (!linux_cpu_times (pid, times)) return errno_error (sc, "process-cpu-times", pid, errno);
#elif defined(__APPLE__)
  if (!mac_cpu_times (pid, times)) return errno_error (sc, "process-cpu-times", pid, errno);
#elif defined(_WIN32)
  if ((uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) {
    return error (sc, "process-not-found-error", "process-cpu-times", pid);
  }
  unsigned long last_error= ERROR_SUCCESS;
  if (!win_cpu_times (pid, times, last_error)) return windows_error (sc, "process-cpu-times", pid, last_error);
#else
  return error (sc, "os-error", "process-cpu-times is unsupported on this platform", pid);
#endif
  return s7_list (sc, 4, s7_make_real (sc, times.user), s7_make_real (sc, times.system),
                  s7_make_real (sc, times.children_user), s7_make_real (sc, times.children_system));
}

static s7_pointer
f_process_memory_info (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-memory-info", pid);
  if (err) return err;

  uint64_t rss              = 0;
  uint64_t vms              = 0;
  uint64_t shared           = 0;
  uint64_t pss              = 0;
  uint64_t priv             = 0;
  bool     shared_available = false;
  bool     pss_available    = false;
  bool     private_available= false;

#if defined(__linux__)
  if (pid > std::numeric_limits<pid_t>::max ()) {
    return error (sc, "process-not-found-error", "process-memory-info", pid);
  }
  if (!linux_memory_info (pid, rss, vms, shared)) {
    return errno_error (sc, "process-memory-info", pid, errno);
  }
  shared_available = true;
  pss_available    = linux_smaps_rollup (pid, pss, priv);
  private_available= pss_available;
#elif defined(__APPLE__)
  struct proc_taskinfo info;
  if (!mac_taskinfo (pid, info)) return errno_error (sc, "process-memory-info", pid, errno);
  rss= info.pti_resident_size;
  vms= info.pti_virtual_size;
#elif defined(_WIN32)
  if ((uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) {
    return error (sc, "process-not-found-error", "process-memory-info", pid);
  }
  HANDLE process= OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION | PROCESS_VM_READ, FALSE, (DWORD) pid);
  if (!process) {
    DWORD last_error= GetLastError ();
    return windows_error (sc, "process-memory-info", pid, last_error);
  }
  PROCESS_MEMORY_COUNTERS_EX counters= {};
  counters.cb                        = sizeof (counters);
  BOOL  success   = GetProcessMemoryInfo (process, (PROCESS_MEMORY_COUNTERS*) &counters, sizeof (counters));
  DWORD last_error= success ? ERROR_SUCCESS : GetLastError ();
  CloseHandle (process);
  if (!success) {
    const char* type= last_error == ERROR_ACCESS_DENIED ? "permission-denied-error" : "os-error";
    return error (sc, type, "process-memory-info", pid);
  }
  rss              = counters.WorkingSetSize;
  vms              = counters.PagefileUsage;
  priv             = counters.PrivateUsage;
  private_available= true;
#elif defined(__EMSCRIPTEN__)
  return error (sc, "os-error", "process-memory-info is unsupported on WASM", pid);
#else
  return error (sc, "os-error", "process-memory-info is unsupported on this platform", pid);
#endif

  s7_pointer values[5];
  s7_int     locs[5];
  values[0]= s7_make_integer (sc, (s7_int) rss);
  values[1]= s7_make_integer (sc, (s7_int) vms);
  values[2]= shared_available ? s7_make_integer (sc, (s7_int) shared) : s7_make_boolean (sc, false);
  values[3]= pss_available ? s7_make_integer (sc, (s7_int) pss) : s7_make_boolean (sc, false);
  values[4]= private_available ? s7_make_integer (sc, (s7_int) priv) : s7_make_boolean (sc, false);
  for (int i= 0; i < 5; i++)
    locs[i]= s7_gc_protect (sc, values[i]);
  s7_pointer result= s7_list (sc, 5, values[0], values[1], values[2], values[3], values[4]);
  for (int i= 4; i >= 0; i--)
    s7_gc_unprotect_at (sc, locs[i]);
  return result;
}

static s7_pointer
f_process_num_threads (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-num-threads", pid);
  if (err) return err;
  uint64_t count= 0;

#if defined(__linux__)
  if (pid > std::numeric_limits<pid_t>::max ()) {
    return error (sc, "process-not-found-error", "process-num-threads", pid);
  }
  linux_proc_status status;
  if (!read_linux_proc_status (pid, status)) {
    return errno_error (sc, "process-num-threads", pid, errno);
  }
  count= (uint64_t) status.threads;
#elif defined(__APPLE__)
  struct proc_taskinfo info;
  if (!mac_taskinfo (pid, info)) return errno_error (sc, "process-num-threads", pid, errno);
  count= info.pti_threadnum;
#elif defined(_WIN32)
  if ((uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) {
    return error (sc, "process-not-found-error", "process-num-threads", pid);
  }
  HANDLE process= OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION, FALSE, (DWORD) pid);
  if (!process) {
    DWORD last_error= GetLastError ();
    return windows_error (sc, "process-num-threads", pid, last_error);
  }
  CloseHandle (process);
  HANDLE snapshot= CreateToolhelp32Snapshot (TH32CS_SNAPTHREAD, 0);
  if (snapshot == INVALID_HANDLE_VALUE) return error (sc, "os-error", "process-num-threads", pid);
  THREADENTRY32 entry;
  entry.dwSize= sizeof (entry);
  BOOL success= Thread32First (snapshot, &entry);
  while (success) {
    if (entry.th32OwnerProcessID == (DWORD) pid) count++;
    entry.dwSize= sizeof (entry);
    success     = Thread32Next (snapshot, &entry);
  }
  CloseHandle (snapshot);
  if (count == 0) return error (sc, "process-not-found-error", "process-num-threads", pid);
#elif defined(__EMSCRIPTEN__)
  return error (sc, "os-error", "process-num-threads is unsupported on WASM", pid);
#else
  return error (sc, "os-error", "process-num-threads is unsupported on this platform", pid);
#endif

  if (count == 0) return error (sc, "os-error", "process-num-threads", pid);
  return s7_make_integer (sc, (s7_int) count);
}

static s7_pointer
f_process_children (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-children", pid);
  if (err) return err;

#if defined(__linux__)
  if (pid > std::numeric_limits<pid_t>::max ()) {
    return error (sc, "process-not-found-error", "process-children", pid);
  }
  s7_pointer result= linux_children (sc, pid);
  if (!result) return errno_error (sc, "process-children", pid, errno);
  return result;
#elif defined(__APPLE__)
  // 先探测进程存在性/权限，再全量枚举按父 pid 过滤。
  if (!mac_pid_exists (pid)) {
    if (errno == EPERM || errno == EACCES) return error (sc, "permission-denied-error", "process-children", pid);
    return error (sc, "process-not-found-error", "process-children", pid);
  }
  s7_pointer result= mac_children (sc, pid);
  if (!result) return errno_error (sc, "process-children", pid, errno);
  return result;
#elif defined(_WIN32)
  if ((uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) {
    return error (sc, "process-not-found-error", "process-children", pid);
  }
  unsigned long last_error= ERROR_SUCCESS;
  HANDLE        process   = (HANDLE) win_open (pid, last_error);
  if (!process) return windows_error (sc, "process-children", pid, last_error);
  CloseHandle (process);
  HANDLE snapshot= CreateToolhelp32Snapshot (TH32CS_SNAPPROCESS, 0);
  if (snapshot == INVALID_HANDLE_VALUE) return error (sc, "os-error", "process-children", pid);
  s7_pointer      result= s7_nil (sc);
  s7_int          loc   = s7_gc_protect (sc, result);
  PROCESSENTRY32W entry;
  entry.dwSize= sizeof (entry);
  if (Process32FirstW (snapshot, &entry)) {
    do {
      if (entry.th32ParentProcessID == (DWORD) pid && entry.th32ProcessID != (DWORD) pid) {
        s7_pointer value= s7_make_integer (sc, (s7_int) entry.th32ProcessID);
        s7_int     vloc = s7_gc_protect (sc, value);
        result          = s7_cons (sc, value, result);
        s7_gc_unprotect_at (sc, vloc);
      }
      entry.dwSize= sizeof (entry);
    } while (Process32NextW (snapshot, &entry));
  }
  CloseHandle (snapshot);
  s7_gc_unprotect_at (sc, loc);
  return result;
#else
  return error (sc, "os-error", "process-children is unsupported on this platform", pid);
#endif
}

static s7_pointer
f_process_cmdline (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-cmdline", pid);
  if (err) return err;
#if defined(__linux__)
  if (pid > std::numeric_limits<pid_t>::max ()) {
    return error (sc, "process-not-found-error", "process-cmdline", pid);
  }
  s7_pointer result= linux_cmdline (sc, pid);
  if (!result) return errno_error (sc, "process-cmdline", pid, errno);
  return result;
#elif defined(__APPLE__)
  // 先探测进程存在性/权限；EINVAL（无权限或不存在）按存在性区分二者。
  if (!mac_pid_exists (pid)) {
    if (errno == EPERM || errno == EACCES) return error (sc, "permission-denied-error", "process-cmdline", pid);
    return error (sc, "process-not-found-error", "process-cmdline", pid);
  }
  s7_pointer result= mac_cmdline (sc, pid);
  if (!result) return errno_error (sc, "process-cmdline", pid, errno);
  return result;
#elif defined(_WIN32)
  unsigned long last_error= ERROR_SUCCESS;
  s7_pointer    result    = win_cmdline (sc, pid, last_error);
  if (!result) return windows_error (sc, "process-cmdline", pid, last_error);
  return result;
#else
  return error (sc, "os-error", "process-cmdline is unsupported on this platform", pid);
#endif
}

} // namespace psutil

void
glue_liii_psutil (s7_scheme* sc) {
  psutil::define_glue (sc, "g_boot-time", "(g_boot-time) => system boot time in seconds since the Unix epoch",
                       psutil::f_boot_time, 0, 0);
  psutil::define_glue (sc, "g_pid-exists?", "(g_pid-exists? pid) => boolean, never raises for integer pid",
                       psutil::f_pid_exists, 0, 1);
  psutil::define_glue (sc, "g_process-name", "(g_process-name [pid]) => string", psutil::f_process_name, 0, 1);
  psutil::define_glue (sc, "g_process-exe", "(g_process-exe [pid]) => string, absolute path", psutil::f_process_exe, 0,
                       1);
  psutil::define_glue (sc, "g_process-ppid", "(g_process-ppid [pid]) => non-negative integer", psutil::f_process_ppid,
                       0, 1);
  psutil::define_glue (sc, "g_process-create-time",
                       "(g_process-create-time [pid]) => real, seconds since the Unix epoch",
                       psutil::f_process_create_time, 0, 1);
  psutil::define_glue (sc, "g_process-status", "(g_process-status [pid]) => symbol", psutil::f_process_status, 0, 1);
  psutil::define_glue (sc, "g_process-cpu-times",
                       "(g_process-cpu-times [pid]) => (user system children-user children-system), seconds",
                       psutil::f_process_cpu_times, 0, 1);
  psutil::define_glue (sc, "g_process-memory-info",
                       "(g_process-memory-info [pid]) => (rss vms shared pss private), bytes or #f",
                       psutil::f_process_memory_info, 0, 1);
  psutil::define_glue (sc, "g_process-num-threads", "(g_process-num-threads [pid]) => positive integer",
                       psutil::f_process_num_threads, 0, 1);
  psutil::define_glue (sc, "g_process-children", "(g_process-children [pid]) => list of child pids",
                       psutil::f_process_children, 0, 1);
  psutil::define_glue (sc, "g_process-cmdline", "(g_process-cmdline [pid]) => list of command-line argument strings",
                       psutil::f_process_cmdline, 0, 1);
  psutil::define_glue (sc, "g_cpu-count", "(g_cpu-count) => logical cpu count as integer, or #f if unavailable",
                       psutil::f_cpu_count, 0, 0);
  psutil::define_glue (sc, "g_system-cpu-times", "(g_system-cpu-times) => (total idle) seconds, system-wide cumulative",
                       psutil::f_system_cpu_times, 0, 0);
  psutil::define_glue (sc, "g_virtual-memory", "(g_virtual-memory) => (total available used free) bytes",
                       psutil::f_virtual_memory, 0, 0);
  psutil::define_glue (sc, "g_swap-memory", "(g_swap-memory) => (total used free sin sout) bytes",
                       psutil::f_swap_memory, 0, 0);
  psutil::define_glue (sc, "g_disk-usage", "(g_disk-usage path) => (total used free) bytes", psutil::f_disk_usage, 1,
                       0);
}

} // namespace goldfish