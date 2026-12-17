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

// 按 PID 查询进程亲缘与创建时刻的 glue：process-ppid / process-create-time，
// 以及各子模块共用的 macOS proc_bsdinfo 封装。
// 公共错误分类与 /proc 解析器见 liii_psutil.hpp；此处只放各平台 per-PID 数据源。
//
// 约束：glue 帧可能通过 s7_error longjmp 退出，因此本文件所有 glue 函数
// 只持有 POD 局部对象；平台查询结果一律写入 POD 结构或定长缓冲，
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
// clang-format off
#include <windows.h>
#include <tlhelp32.h>
// clang-format on
#elif defined(__APPLE__)
#include <libproc.h>
#include <sys/proc_info.h>
#include <unistd.h>
#elif defined(__linux__)
#include <unistd.h>
#endif

namespace goldfish {
namespace psutil {

#if defined(__linux__)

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

#elif defined(__APPLE__)

bool
mac_bsdinfo (s7_int pid, struct proc_bsdinfo& info) {
  if (pid <= 0 || pid > std::numeric_limits<int>::max ()) {
    errno= ESRCH;
    return false;
  }
  int result= proc_pidinfo ((int) pid, PROC_PIDTBSDINFO, 0, &info, PROC_PIDTBSDINFO_SIZE);
  if (result == PROC_PIDTBSDINFO_SIZE) return true;
  if (result >= 0 && result < PROC_PIDTBSDINFO_SIZE) errno= EIO;
  else if (errno == 0) errno= ESRCH;
  return false;
}

bool
mac_pid_exists (s7_int pid) {
  struct proc_bsdinfo info;
  if (mac_bsdinfo (pid, info)) return true;
  // 进程存在但当前用户无权限查询时 proc_pidinfo 报 EPERM。
  return errno == EPERM;
}

#elif defined(_WIN32)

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

#endif

// ---------- glue ----------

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

void
glue_psutil_identity (s7_scheme* sc) {
  define_glue (sc, "g_process-ppid", "(g_process-ppid [pid]) => non-negative integer", f_process_ppid, 0, 1);
  define_glue (sc, "g_process-create-time", "(g_process-create-time [pid]) => real, seconds since the Unix epoch",
               f_process_create_time, 0, 1);
}

} // namespace psutil
} // namespace goldfish
