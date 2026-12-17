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

// 按 PID 查询进程资源信息的 glue：process-cpu-times / process-memory-info /
// process-num-threads（后两者由 Phase 1 迁移而来）。
// process-children 见 liii_psutil_children.cpp；
// 公共错误分类与 /proc 解析器见 liii_psutil.hpp，此处只放各平台 per-PID 数据源。
//
// 约束：glue 帧可能通过 s7_error longjmp 退出，因此本文件所有 glue 函数
// 只持有 POD 局部对象；平台查询结果一律写入 POD 结构或 s7 对象，
// std::string / std::vector 只允许出现在不抛错的辅助函数内部。

#include "liii_psutil.hpp"
#include "s7.h"
#include <cerrno>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <string>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#ifndef NOMINMAX
#define NOMINMAX
#endif
// windows.h 必须先于 psapi.h，提供后者依赖的 Win32 类型和调用约定。
// clang-format off
#include <windows.h>
#include <psapi.h>
#include <tlhelp32.h>
// clang-format on
#elif defined(__APPLE__)
#include <libproc.h>
#include <unistd.h>
#elif defined(__linux__)
#include <unistd.h>
#endif

// tbox 头放在所有 std 与平台头之后，避免污染宏与 ABI。
#include <tbox/tbox.h>

namespace goldfish {
namespace psutil {

// CPU 累计时间（秒），user/system 分开，children_* 为已回收子进程的累计值。
struct cpu_times {
  double user           = 0.0;
  double system         = 0.0;
  double children_user  = 0.0;
  double children_system= 0.0;
};

#if defined(__linux__)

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

#elif defined(__APPLE__)

static bool
mac_taskinfo (s7_int pid, struct proc_taskinfo& info) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) {
    errno= ESRCH;
    return false;
  }
  int result= proc_pidinfo ((int) pid, PROC_PIDTASKINFO, 0, &info, PROC_PIDTASKINFO_SIZE);
  if (result == PROC_PIDTASKINFO_SIZE) return true;
  if (result < 0 && errno == 0) errno= ESRCH;
  if (result >= 0 && result < PROC_PIDTASKINFO_SIZE) errno= EIO;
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

#elif defined(_WIN32)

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

#endif

// ---------- glue ----------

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

void
glue_psutil_resource (s7_scheme* sc) {
  define_glue (sc, "g_process-cpu-times",
               "(g_process-cpu-times [pid]) => (user system children-user children-system), seconds",
               f_process_cpu_times, 0, 1);
  define_glue (sc, "g_process-memory-info",
               "(g_process-memory-info [pid]) => (rss vms shared pss private), bytes or #f", f_process_memory_info, 0,
               1);
  define_glue (sc, "g_process-num-threads", "(g_process-num-threads [pid]) => positive integer", f_process_num_threads,
               0, 1);
}

} // namespace psutil
} // namespace goldfish
