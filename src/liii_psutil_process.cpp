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

// 按 PID 查询进程身份与生命周期的 glue：pid-exists? / process-name /
// process-exe / process-status。
// 公共错误分类与 /proc 解析器见 liii_psutil.hpp；此处只放各平台 per-PID 数据源。
// process-ppid / process-create-time 见 liii_psutil_identity.cpp。
//
// 约束：glue 帧可能通过 s7_error longjmp 退出，因此本文件所有 glue 函数
// 只持有 POD 局部对象；平台查询结果一律写入调用方提供的定长缓冲或 POD 结构，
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
#include <vector>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#ifndef NOMINMAX
#define NOMINMAX
#endif
// clang-format off
#include <windows.h>
#include <tlhelp32.h>
// clang-format on
#elif defined(__APPLE__)
#include <libproc.h>
#include <sys/param.h>
#include <sys/proc_info.h>
#include <unistd.h>
#elif defined(__linux__)
#include <unistd.h>
// tbox 头放在所有 std 与平台头之后，避免污染宏与 ABI。
#include <tbox/tbox.h>
#endif

namespace goldfish {
namespace psutil {

// 校验 pid 参数类型（不做正数校验），供 pid-exists? 使用：
// 非整数报 type-error，pid <= 0 交给调用方返回 #f。
s7_pointer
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

// 统一状态符号（对齐 psutil 语义）：running / sleeping / stopped / zombie / idle。
static s7_pointer
status_symbol (s7_scheme* sc, const char* name) {
  return s7_make_symbol (sc, name);
}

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

// macOS pbi_status 取值（BSD sys/proc.h：SIDL/SRUN/SSTOP/SSLEEP/SZOMB）。
// 用本地枚举而非直接引用宏，避免依赖各 SDK 头文件里宏的可见性；宏可见时做 static_assert 校验。
enum : uint32_t {
  kMacStatusIdle    = 1,
  kMacStatusRunning = 2,
  kMacStatusStopped = 3,
  kMacStatusSleeping= 4,
  kMacStatusZombie  = 5
};

#if defined(SIDL) && defined(SRUN) && defined(SSTOP) && defined(SSLEEP) && defined(SZOMB)
static_assert (kMacStatusIdle == SIDL && kMacStatusRunning == SRUN && kMacStatusStopped == SSTOP &&
                   kMacStatusSleeping == SSLEEP && kMacStatusZombie == SZOMB,
               "macOS process status constants changed");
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

#elif defined(_WIN32)

// Windows per-PID 查询统一返回 GetLastError 原始码，交给 windows_error 分类。
void*
win_open (s7_int pid, unsigned long& last_error) {
  HANDLE process= OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION, FALSE, (DWORD) pid);
  if (!process) last_error= GetLastError ();
  return process;
}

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

#endif

// ---------- glue ----------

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

void
glue_psutil_process (s7_scheme* sc) {
  define_glue (sc, "g_pid-exists?", "(g_pid-exists? pid) => boolean, never raises for integer pid", f_pid_exists, 0, 1);
  define_glue (sc, "g_process-name", "(g_process-name [pid]) => string", f_process_name, 0, 1);
  define_glue (sc, "g_process-exe", "(g_process-exe [pid]) => string, absolute path", f_process_exe, 0, 1);
  define_glue (sc, "g_process-status", "(g_process-status [pid]) => symbol", f_process_status, 0, 1);
}

} // namespace psutil
} // namespace goldfish
