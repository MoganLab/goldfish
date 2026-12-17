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

#ifndef GOLDFISH_LIII_PSUTIL_HPP
#define GOLDFISH_LIII_PSUTIL_HPP

#include "s7.h"
#include <cstddef>
#include <cstdint>
#include <string>

// 重要约束：本模块中任何可能调用 s7_error（它会 longjmp）的栈帧，
// 都不得持有 std::string / std::vector 等带析构的局部对象——longjmp 跳过析构
// 在 MSVC 下会造成堆损坏（0xC0000374），且暴露时机与分配块大小相关，
// 表现为"某些消息长度才崩"的偶发崩溃。因此：
//   * 错误消息一律用栈缓冲 + snprintf 拼接；
//   * 平台查询结果用 POD 结构/数组回传，std::string 只允许出现在
//     自身不会抛错、且在抛错前已返回的辅助函数内部。
// 同理，不要在此处定义名为 glue_define 的 inline 函数：
// src/goldfish.hpp 已有 goldfish::glue_define，函数体不同的同名 inline 属于 ODR 违例。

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

// glue 注册入口：liii_psutil.cpp 注册系统函数并汇总各子模块；
// 其余三个 cpp 按职责拆分，保证单文件不超过 400 行：
//   liii_psutil_process.cpp  —— pid-exists? / process-name / process-exe / process-status
//   liii_psutil_identity.cpp —— process-ppid / process-create-time
//   liii_psutil_resource.cpp —— process-cpu-times / process-memory-info / process-num-threads
//   liii_psutil_children.cpp —— process-children
void glue_psutil_process (s7_scheme* sc);
void glue_psutil_identity (s7_scheme* sc);
void glue_psutil_resource (s7_scheme* sc);
void glue_psutil_children (s7_scheme* sc);

// ---------- 公共设施（定义于 liii_psutil.cpp） ----------

s7_pointer error (s7_scheme* sc, const char* type, const char* operation, s7_int pid);

s7_pointer system_error (s7_scheme* sc, const char* operation);

// 将 tbox 归一化错误态（tb_syserror_state，值域为 TB_STATE_SYSERROR_*）翻译为对外错误符号。
// 头文件不引入 tbox，避免 tbox 头污染本文件包含者的 std/windows 头宏与 ABI。
s7_pointer state_error (s7_scheme* sc, const char* operation, s7_int pid, std::size_t state);

// errno 路径：ESRCH 先判为进程不存在，其余交给 tb_syserror_state 归一。
s7_pointer errno_error (s7_scheme* sc, const char* operation, s7_int pid, int err);

// 校验可选 pid 参数：缺省取当前进程 pid；非整数报 type-error，pid<=0 报 value-error。
// 返回 NULL 表示校验通过。
s7_pointer check_pid (s7_scheme* sc, s7_pointer args, const char* function, s7_int& pid);

// 同 check_pid，但不做正数校验（pid<=0 交给调用方自行处理），供 pid-exists? 使用。
s7_pointer pid_argument (s7_scheme* sc, s7_pointer args, const char* function, s7_int& pid);

#if defined(_WIN32)
// 将 GetLastError() 原始码映射到 process-not-found / permission-denied / os-error。
s7_pointer windows_error (s7_scheme* sc, const char* operation, s7_int pid, unsigned long error);

// OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION)：失败返回 NULL 并回传 GetLastError。
// 用 void* 避免头文件引入 windows.h；实现与调用方均在 _WIN32 下按 HANDLE 使用。
void* win_open (s7_int pid, unsigned long& last_error);
#endif

#if defined(__APPLE__)
// macOS per-PID 基础信息（proc_pidinfo 的 PROC_PIDTBSDINFO 封装），多个子模块共用。
// 前置声明 struct proc_bsdinfo：定义方与调用方均自行包含 <libproc.h>。
struct proc_bsdinfo;

// 读取 proc_bsdinfo。失败返回 false 并设置 errno（errno 为 0 时补 ESRCH）。
bool mac_bsdinfo (s7_int pid, struct proc_bsdinfo& info);

// 进程存在性探测：存在、或存在但无权限（EPERM）时返回 true；
// 不存在时返回 false 并设置 errno（未知错误补 ESRCH）。
bool mac_pid_exists (s7_int pid);
#endif

// 当前进程 pid：WASM 无进程概念，固定返回 1。
s7_int current_pid ();

#if defined(__linux__)
// /proc/<pid>/status 一次性解析结果：name/ppid/state/threads 共用一次文件读取。
// POD 结构：解析结果要跨越"可能抛错"的 glue 栈帧，不能带析构对象。
struct linux_proc_status {
  char      name[256];
  long long ppid   = -1;
  char      state  = 0;
  long long threads= 0;
};

// 读取并解析 /proc/<pid>/status。失败时返回 false 并设置 errno
// （ENOENT 表示进程不存在，EACCES 表示无权限）。
bool read_linux_proc_status (s7_int pid, linux_proc_status& out);

// 用 tbox 读取小文本文件的全部内容（/proc 伪文件 st_size 为 0，须循环读到 EOF）。
// 失败返回 false 并保留 tbox 侧错误态（tb_syserror_state 可查询）。
// 仅供不会抛错的辅助函数内部使用，调用方不得在可能 s7_error 的帧里持有其 std::string。
bool read_small_file (const char* path, std::string& out);

// 解析 /proc/stat 的 btime 行，得到系统启动时刻（Unix epoch 秒）。
bool linux_boot_time (double& out);

// 拼接 /proc/<pid>/<name> 路径。仅供不抛错的辅助函数内部使用。
std::string proc_path (s7_int pid, const char* name);
#endif

} // namespace psutil
} // namespace goldfish

#endif // GOLDFISH_LIII_PSUTIL_HPP
