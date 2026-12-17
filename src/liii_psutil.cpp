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

#include "liii_psutil.hpp"
#include "s7.h"
#include <cerrno>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <ctime>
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
#include <sys/sysctl.h>
#include <sys/time.h>
#include <unistd.h>
#elif defined(__linux__)
#include <unistd.h>
#endif

// tbox 头放在所有 std 与平台头之后：它会拉入 windows.h 等平台头，
// 提前包含可能改变 std 头/Windows 宏状态，造成跨 TU 的 ABI 不一致。
#include <tbox/tbox.h>

namespace goldfish {
namespace psutil {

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
#endif

s7_pointer
check_pid (s7_scheme* sc, s7_pointer args, const char* function, s7_int& pid) {
  if (s7_is_null (sc, args)) {
#if defined(_WIN32)
    pid= (s7_int) GetCurrentProcessId ();
#elif !defined(__EMSCRIPTEN__)
    pid= (s7_int) getpid ();
#else
    pid= 1;
#endif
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

#if defined(__linux__)
bool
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

bool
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
#endif

#if defined(__linux__)
bool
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

static std::string
proc_path (s7_int pid, const char* name) {
  return "/proc/" + std::to_string (pid) + "/" + name;
}

static bool
linux_memory_info (s7_int pid, uint64_t& rss, uint64_t& vms) {
  std::string text;
  if (!read_small_file (proc_path (pid, "statm").c_str (), text)) return false;
  unsigned long long virtual_pages = 0;
  unsigned long long resident_pages= 0;
  if (sscanf (text.c_str (), "%llu %llu", &virtual_pages, &resident_pages) != 2) {
    errno= EIO;
    return false;
  }
  tb_size_t page_size= tb_page_size ();
  if (page_size == 0) {
    errno= EIO;
    return false;
  }
  vms= (uint64_t) virtual_pages * (uint64_t) page_size;
  rss= (uint64_t) resident_pages * (uint64_t) page_size;
  return true;
}

static bool
linux_proportional_set_memory_size (s7_int pid, uint64_t& pss) {
  std::string text;
  if (!read_small_file (proc_path (pid, "smaps_rollup").c_str (), text)) return false;
  size_t pos= text.find ("Pss:");
  if (pos == std::string::npos) return false;
  unsigned long long kib= 0;
  if (sscanf (text.c_str () + pos, "Pss: %llu kB", &kib) != 1) return false;
  pss= (uint64_t) kib * 1024;
  return true;
}

#endif

static s7_pointer
f_process_memory_info (s7_scheme* sc, s7_pointer args) {
  s7_int     pid= 0;
  s7_pointer err= check_pid (sc, args, "process-memory-info", pid);
  if (err) return err;

  uint64_t rss          = 0;
  uint64_t vms          = 0;
  uint64_t pss          = 0;
  bool     pss_available= false;

#if defined(__linux__)
  if (pid > std::numeric_limits<pid_t>::max ()) {
    return error (sc, "process-not-found-error", "process-memory-info", pid);
  }
  if (!linux_memory_info (pid, rss, vms)) {
    return errno_error (sc, "process-memory-info", pid, errno);
  }
  pss_available= linux_proportional_set_memory_size (pid, pss);
#elif defined(__APPLE__)
  if (pid > std::numeric_limits<int>::max ()) {
    return error (sc, "process-not-found-error", "process-memory-info", pid);
  }
  struct proc_taskinfo info;
  int                  result= proc_pidinfo ((int) pid, PROC_PIDTASKINFO, 0, &info, PROC_PIDTASKINFO_SIZE);
  if (result <= 0) return errno_error (sc, "process-memory-info", pid, errno);
  if (result < PROC_PIDTASKINFO_SIZE) return error (sc, "os-error", "process-memory-info", pid);
  rss= info.pti_resident_size;
  vms= info.pti_virtual_size;
#elif defined(_WIN32)
  if ((uint64_t) pid > (std::numeric_limits<DWORD>::max) ()) {
    return error (sc, "process-not-found-error", "process-memory-info", pid);
  }
  HANDLE process= OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION, FALSE, (DWORD) pid);
  if (!process) {
    DWORD last_error= GetLastError ();
    return windows_error (sc, "process-memory-info", pid, last_error);
  }
  PROCESS_MEMORY_COUNTERS counters= {};
  counters.cb                     = sizeof (counters);
  BOOL  success                   = GetProcessMemoryInfo (process, &counters, sizeof (counters));
  DWORD last_error                = success ? ERROR_SUCCESS : GetLastError ();
  CloseHandle (process);
  if (!success) {
    const char* type= last_error == ERROR_ACCESS_DENIED ? "permission-denied-error" : "os-error";
    return error (sc, type, "process-memory-info", pid);
  }
  rss= counters.WorkingSetSize;
  vms= counters.PagefileUsage;
#elif defined(__EMSCRIPTEN__)
  return error (sc, "os-error", "process-memory-info is unsupported on WASM", pid);
#else
  return error (sc, "os-error", "process-memory-info is unsupported on this platform", pid);
#endif

  s7_pointer rss_value    = s7_make_integer (sc, (s7_int) rss);
  s7_int     rss_loc      = s7_gc_protect (sc, rss_value);
  s7_pointer vms_value    = s7_make_integer (sc, (s7_int) vms);
  s7_int     vms_loc      = s7_gc_protect (sc, vms_value);
  s7_pointer pss_value    = pss_available ? s7_make_integer (sc, (s7_int) pss) : s7_make_boolean (sc, false);
  s7_int     pss_loc      = s7_gc_protect (sc, pss_value);
  s7_pointer scheme_result= s7_list (sc, 3, rss_value, vms_value, pss_value);
  s7_gc_unprotect_at (sc, pss_loc);
  s7_gc_unprotect_at (sc, vms_loc);
  s7_gc_unprotect_at (sc, rss_loc);
  return scheme_result;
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
  if (pid > std::numeric_limits<int>::max ()) {
    return error (sc, "process-not-found-error", "process-num-threads", pid);
  }
  struct proc_taskinfo info;
  int                  result= proc_pidinfo ((int) pid, PROC_PIDTASKINFO, 0, &info, PROC_PIDTASKINFO_SIZE);
  if (result <= 0) return errno_error (sc, "process-num-threads", pid, errno);
  if (result < PROC_PIDTASKINFO_SIZE) return error (sc, "os-error", "process-num-threads", pid);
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

void
glue_psutil (s7_scheme* sc) {
  define_glue (sc, "g_process-memory-info", "(g_process-memory-info [pid]) => (rss vms pss), sizes in bytes",
               f_process_memory_info, 0, 1);
  define_glue (sc, "g_process-num-threads", "(g_process-num-threads [pid]) => positive integer", f_process_num_threads,
               0, 1);
  define_glue (sc, "g_boot-time", "(g_boot-time) => system boot time in seconds since the Unix epoch", f_boot_time, 0,
               0);
}

} // namespace psutil

void
glue_liii_psutil (s7_scheme* sc) {
  psutil::glue_psutil (sc);
  psutil::glue_psutil_process (sc);
}

} // namespace goldfish
