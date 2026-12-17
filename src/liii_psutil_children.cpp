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

// 按 PID 查询直接子进程的 glue：process-children。
// 公共错误分类与 /proc 解析器见 liii_psutil.hpp；此处只放各平台 per-PID 数据源。
//
// 约束：glue 帧可能通过 s7_error longjmp 退出，因此本文件所有 glue 函数
// 只持有 POD 局部对象；平台查询结果一律写入 s7 对象，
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
#include <sys/proc_info.h>
#include <unistd.h>
#elif defined(__linux__)
#include <unistd.h>
#endif

namespace goldfish {
namespace psutil {

#if defined(__linux__)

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

#elif defined(__APPLE__)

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

#endif

// ---------- glue ----------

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

void
glue_psutil_children (s7_scheme* sc) {
  define_glue (sc, "g_process-children", "(g_process-children [pid]) => list of child pids", f_process_children, 0, 1);
}

} // namespace psutil
} // namespace goldfish
