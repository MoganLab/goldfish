//
// Copyright (C) 2024 The Goldfish Scheme Authors
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
// WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
// License for the specific language governing permissions and limitations
// under the License.
//

#include "liii_subprocess.hpp"
#include "s7.h"
#include <algorithm>
#include <atomic>
#include <cstdio>
#include <cstring>
#include <mutex>
#include <sstream>
#include <string>
#include <tbox/tbox.h>
#include <thread>
#include <utility>
#include <vector>

#ifdef TB_CONFIG_OS_WINDOWS
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <tlhelp32.h>
#include <windows.h>
#else
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <sys/ioctl.h>
#include <sys/wait.h>
#include <unistd.h>

#ifndef tb_pipefile2fd
#define tb_pipefile2fd(file) (tb_int_t) ((file) ? (((tb_long_t) (file)) - 1) : -1)
#endif

static void
set_pipe_cloexec (tb_pipe_file_ref_t p) {
  if (p) {
    int fd= tb_pipefile2fd (p);
    if (fd >= 0) {
      fcntl (fd, F_SETFD, FD_CLOEXEC);
    }
  }
}

static void
set_pipe_pair_cloexec (tb_pipe_file_ref_t pipe[2]) {
  set_pipe_cloexec (pipe[0]);
  set_pipe_cloexec (pipe[1]);
}

// 查询管道中已缓冲的字节数，用于区分“可读”与“已到达末尾”。
// 管道写端关闭后，Linux 的 poll 仅返回 POLLHUP，而 BSD/macOS 会同时返回
// POLLIN|POLLHUP，因此不能只看 revents 判断是否还有数据可读。
static bool
pipe_has_buffered_data (int fd) {
  int avail= 0;
  if (ioctl (fd, FIONREAD, &avail) != 0) return true; // 无法探测时保守视为可读
  return avail > 0;
}

// tbox (tb_init) sets SIGPIPE to SIG_IGN, which child processes would otherwise
// inherit across fork/exec and fail to terminate on broken pipes (e.g. `cmd | head`).
// Temporarily restore SIG_DFL around process creation under a mutex.
//
// 注意：sigaction 是进程级状态，SIG_DFL 窗口对所有线程可见。若其它线程
// （如 input 写线程）恰在窗口内 write 到 broken pipe，SIGPIPE 默认处置会
// 杀死整个进程。因此写线程必须自行 pthread_sigmask 屏蔽 SIGPIPE，
// 使 write 返回 EPIPE 而不依赖进程级处置（见 input_writer 线程体）。
struct ScopedSigpipeDefault {
  std::unique_lock<std::mutex> lock;
  struct sigaction             old_act;
  bool                         restored= false;

  static std::mutex& sigpipe_mutex () {
    static std::mutex m;
    return m;
  }

  ScopedSigpipeDefault () : lock (sigpipe_mutex ()) {
    struct sigaction dfl;
    std::memset (&dfl, 0, sizeof (dfl));
    dfl.sa_handler= SIG_DFL;
    sigemptyset (&dfl.sa_mask);
    if (sigaction (SIGPIPE, &dfl, &old_act) == 0) {
      restored= true;
    }
  }

  ~ScopedSigpipeDefault () {
    if (restored) {
      sigaction (SIGPIPE, &old_act, nullptr);
    }
  }
};

// 后台作业控制信号 SIGTTIN/SIGTTOU：子进程在共享宿主终端的会话里以
// 后台进程组读 /dev/tty 或写终端时会被内核停止（T 态）。它既不退出也不
// 产生输出，tbox 的 wait 会一直等到超时，最终被上层报成 "timed out"，
// 真实的认证/终端错误（stderr）全部丢失。典型例子：无 askpass 的 sudo。
//
// 派生期间把宿主处置改为 SIG_IGN 并让子进程继承（exec 保留 SIG_IGN），
// 终端读写因此直接返回 EIO，命令得以立刻失败并输出自己的 stderr。
// 派生结束即恢复宿主原处置，不影响宿主自身的终端行为。
//
// 与 SIGPIPE 不同：SIG_IGN 不会杀死宿主，因此不与 ScopedSigpipeDefault
// 共用互斥锁（共用会在同一线程内重复加锁而死锁）。
struct ScopedTtySignalsIgnored {
  struct sigaction old_ttin;
  struct sigaction old_ttou;
  bool             saved= false;

  ScopedTtySignalsIgnored () {
    struct sigaction ign;
    std::memset (&ign, 0, sizeof (ign));
    ign.sa_handler= SIG_IGN;
    sigemptyset (&ign.sa_mask);
    saved= sigaction (SIGTTIN, &ign, &old_ttin) == 0 && sigaction (SIGTTOU, &ign, &old_ttou) == 0;
  }

  ~ScopedTtySignalsIgnored () {
    if (saved) {
      sigaction (SIGTTIN, &old_ttin, nullptr);
      sigaction (SIGTTOU, &old_ttou, nullptr);
    }
  }
};

// tbox 的 tb_process_wait 只回报正常退出码：子进程被信号杀死或被停止时
// 返回 -1，与"仍在运行"无法区分。上层于是把毫秒级死亡当作存活，一直等到
// 超时才强杀，并把 -1 报成 "Command timed out after N seconds"（输出与
// stderr 全空）。这里用 WUNTRACED|WNOHANG 取原始 wait 状态并区分：
//   1 = 已退出（exit_code 为退出码，被信号杀死时 128+signum，对齐 shell）
//   2 = 被停止（stopped_signum 为停止信号，需唤醒或强杀后回收）
//   0 = 仍在运行，-1 = 等待失败/已被回收
static tb_long_t
probe_child_status (tb_int_t pid, tb_long_t* exit_code, int* stopped_signum) {
  *exit_code     = -1;
  *stopped_signum= 0;
  if (pid <= 0) return -1;
  int status= 0;
  int r     = waitpid (pid, &status, WNOHANG | WUNTRACED);
  if (r <= 0) return r == 0 ? 0 : -1;
  if (WIFSTOPPED (status)) {
    *stopped_signum= WSTOPSIG (status);
    return 2;
  }
  if (WIFEXITED (status)) *exit_code= WEXITSTATUS (status);
  else if (WIFSIGNALED (status)) *exit_code= 128 + WTERMSIG (status);
  return 1;
}

// 被停止的子进程不会自行退出：先 SIGCONT 唤醒，让它跑完自己的错误处理并
// 输出 stderr；有界等待后仍不退出则强杀整个进程组。停止信号一并回传，
// 由调用方写入 stderr，避免"命令毫无输出地失败"。
static void
resume_or_kill_stopped_child (tb_process_ref_t process, tb_int_t pid, int stop_sig, tb_long_t* status) {
  if (pid > 1) kill (-pid, SIGCONT);
  kill (pid, SIGCONT);
  tb_long_t code= -1;
  int       sig = 0;
  for (int i= 0; i < 20; ++i) {
    if (probe_child_status (pid, &code, &sig) == 1) {
      *status= code;
      return;
    }
    tb_msleep (10);
  }
  if (pid > 1) kill (-pid, SIGKILL);
  kill (pid, SIGKILL);
  tb_process_wait (process, status, -1);
}
#endif

#if !defined(TB_CONFIG_OS_WINDOWS) && !defined(__EMSCRIPTEN__)
#include <wordexp.h>
#endif

namespace goldfish {

using std::string;
using std::to_string;
using std::vector;

enum class redirect_mode { tee, capture, inherit, discard, file };

static s7_int g_process_type_tag= 0;

inline s7_pointer
subprocess_type_error (s7_scheme* sc, const char* msg, s7_pointer arg) {
  return s7_error (sc, s7_make_symbol (sc, "type-error"), s7_list (sc, 2, s7_make_string (sc, msg), arg));
}

#ifdef TB_CONFIG_OS_WINDOWS
static tb_int_t
get_process_pid (tb_process_ref_t process) {
  if (!process) return -1;
  struct win_proc {
    STARTUPINFOEX       si;
    STARTUPINFO*        psi;
    PROCESS_INFORMATION pi;
  };
  return (tb_int_t) (((win_proc*) process)->pi.dwProcessId);
}

static HANDLE
create_process_job () {
  HANDLE h_job= CreateJobObject (NULL, NULL);
  if (h_job) {
    JOBOBJECT_EXTENDED_LIMIT_INFORMATION jeli;
    memset (&jeli, 0, sizeof (jeli));
    jeli.BasicLimitInformation.LimitFlags= JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE | JOB_OBJECT_LIMIT_BREAKAWAY_OK;
    SetInformationJobObject (h_job, JobObjectExtendedLimitInformation, &jeli, sizeof (jeli));
  }
  return h_job;
}

static void
assign_process_to_job (HANDLE h_job, tb_process_ref_t process) {
  if (h_job && process) {
    struct win_proc {
      STARTUPINFOEX       si;
      STARTUPINFO*        psi;
      PROCESS_INFORMATION pi;
    };
    HANDLE h_proc= ((win_proc*) process)->pi.hProcess;
    if (h_proc && h_proc != INVALID_HANDLE_VALUE) {
      AssignProcessToJobObject (h_job, h_proc);
    }
  }
}

// 以原生 API 杀进程树：Toolhelp32Snapshot 一次性枚举系统快照，按父子关系收集
// root 的全部后代（含自身），子孙先于祖先逐个 OpenProcess 加 TerminateProcess 强杀。
// 替代原 system("taskkill /F /T")：后者需派生 cmd 与 taskkill.exe 两个外部进程，
// 大进程树（如 gf test --all 的并行测试）下同步阻塞数百毫秒到数秒，且依赖 PATH 解析；
// 快照加逐个终止为毫秒级、无外部进程依赖。快照先于杀动作，杀过程中孤儿的重父化
// 不影响按 PID 终止；已死或权限不足的 PID 由 OpenProcess 失败静默跳过。
// 该函数在 TerminateJobObject 之后调用：Job 内全树已被同步终止，此处兜底
// 逃逸出 Job 的残余进程（Job 未开放 breakaway，逃逸属罕见路径）。
static void
windows_kill_tree_by_api (int root_pid) {
  if (root_pid <= 0) return;
  HANDLE snap= CreateToolhelp32Snapshot (TH32CS_SNAPPROCESS, 0);
  if (snap == INVALID_HANDLE_VALUE) return;
  vector<std::pair<DWORD, DWORD>> procs; // (pid, ppid)
  PROCESSENTRY32                  pe;
  memset (&pe, 0, sizeof (pe));
  pe.dwSize= sizeof (pe);
  if (Process32First (snap, &pe)) {
    do {
      procs.push_back ({pe.th32ProcessID, pe.th32ParentProcessID});
    } while (Process32Next (snap, &pe));
  }
  CloseHandle (snap);

  vector<DWORD> tree;
  tree.push_back ((DWORD) root_pid);
  for (size_t i= 0; i < tree.size (); ++i) {
    DWORD cur= tree[i];
    for (const auto& pp : procs) {
      if (pp.second == cur) {
        tree.push_back (pp.first);
      }
    }
  }

  for (auto it= tree.rbegin (); it != tree.rend (); ++it) {
    HANDLE h= OpenProcess (PROCESS_TERMINATE, FALSE, *it);
    if (h) {
      TerminateProcess (h, 1);
      CloseHandle (h);
    }
  }
}
#else
extern "C" tb_int_t tb_process_pid (tb_process_ref_t self);
static tb_int_t
get_process_pid (tb_process_ref_t process) {
  if (!process) return -1;
  return tb_process_pid (process);
}
#endif

struct Subprocess {
  tb_process_ref_t process  = tb_null;
  int              pid      = -1;
  bool             exited   = false;
  tb_long_t        exit_code= -1;
  bool             closed   = false;
  // :detached #t —— 进程生命周期与宿主脱钩（驻留）：不创建/不入 Job，
  // close_all（含 GC 析构）不杀进程只释放句柄；显式 kill/kill-tree 仍可清理。
  bool detached= false;

#ifdef TB_CONFIG_OS_WINDOWS
  HANDLE h_in_write= NULL;
  HANDLE h_out_read= NULL;
  HANDLE h_err_read= NULL;
  HANDLE h_job     = NULL;
#else
  tb_pipe_file_ref_t in_pipe            = tb_null;
  int                guarded_stdin_write= -1;
  // 父进程保留的 guard 管道读端副本（CLOEXEC，不传递给子进程）：
  // 哨兵字节写入后驻留于管道缓冲，子进程读取后 read 端 FIONREAD 归零。
  // 探测 read 端而非 write 端，以兼容 macOS/BSD（write 端 FIONREAD 语义不一致）。
  int                guarded_stdin_probe= -1;
  tb_pipe_file_ref_t out_pipe           = tb_null;
  tb_pipe_file_ref_t err_pipe           = tb_null;
#endif

  string stdout_buffer;
  string stderr_buffer;
  bool   stdout_eof         = false;
  bool   stderr_eof         = false;
  bool   stdin_read_detected= false;
  // 仅 guarded stdin 才需要哨兵探测；其余 stdin 来源一律不上报，避免 :input /
  // 'pipe 场景被误判为 'stdin-read。
  bool stdin_guarded= false;

  // :input 写线程：process-spawn 的 :input 由独立线程异步写入并关闭写端，
  // Scheme 侧不再同步阻塞写（首级 stdout 此刻无人排空，同步写会与子进程互相
  // 等待造成死锁，且 :timeout 尚未开始计时）。
  // input_buffer 持有输入副本（s7 字符串可能在 spawn 返回后被 GC）；线程只在
  // close_stdin()/析构 join 之后才结束，副本生命周期安全。
  std::thread         input_writer;
  std::atomic<bool>   input_writer_stop{false};
  std::atomic<size_t> input_bytes_written{0};
  string              input_buffer;
  bool                input_writer_active= false;
#ifdef TB_CONFIG_OS_WINDOWS
  // 写线程独占 h_in_write（写完即关闭，子进程 stdin 收到 EOF）；主线程保留一份
  // 不可继承副本，仅用于 CancelIoEx 打断挂起的 WriteFile。
  std::atomic<HANDLE> input_cancel_handle{nullptr};
#endif

  tb_hong_t last_activity_time= 0;

  bool stdin_was_read () {
    if (!stdin_guarded) return false;
    if (stdin_read_detected) return true;
#ifdef TB_CONFIG_OS_WINDOWS
    if (!h_in_write) return false;
    DWORD available= 0;
    if (!PeekNamedPipe (h_in_write, NULL, 0, NULL, &available, NULL)) return false;
    stdin_read_detected= available == 0;
#else
    if (guarded_stdin_probe < 0) return false;
    int available= 0;
    if (ioctl (guarded_stdin_probe, FIONREAD, &available) != 0) return false;
    stdin_read_detected= available == 0;
#endif
    return stdin_read_detected;
  }

  // 启动 :input 写线程：写端所有权从 in_pipe / h_in_write 移交给线程，线程写完
  // （或失败）即关闭写端，使子进程 stdin 收到 EOF；close_stdin 不再重复关闭。
  void start_input_writer () {
#ifdef TB_CONFIG_OS_WINDOWS
    if (!h_in_write) return;
    HANDLE h       = h_in_write;
    h_in_write     = NULL;
    HANDLE h_cancel= NULL;
    DuplicateHandle (GetCurrentProcess (), h, GetCurrentProcess (), &h_cancel, 0, FALSE, DUPLICATE_SAME_ACCESS);
    input_cancel_handle= h_cancel;
    input_writer_active= true;
    input_writer       = std::thread ([this, h] () {
      const char* data= input_buffer.data ();
      size_t      len = input_buffer.size ();
      size_t      off = 0;
      while (off < len && !input_writer_stop.load (std::memory_order_acquire)) {
        DWORD want   = (DWORD) (std::min) (len - off, (size_t) (1 << 16));
        DWORD written= 0;
        if (!WriteFile (h, data + off, want, &written, NULL) || written == 0) break;
        off+= written;
        input_bytes_written.store (off, std::memory_order_release);
      }
      input_bytes_written.store (off, std::memory_order_release);
      CloseHandle (h);
      // 关闭主线程持有的写端副本：管道写端全部释放后子进程 stdin 才会收到
      // EOF；否则 cat 会无限等待输入。input_cancel_handle 只在 stop_input_writer
      // 未提前取消时由本线程关闭，用原子交换避免双关。
      HANDLE h_c= input_cancel_handle.exchange (NULL, std::memory_order_acq_rel);
      if (h_c) CloseHandle (h_c);
    });
#else
    if (!in_pipe) return;
    tb_pipe_file_ref_t w= in_pipe;
    in_pipe             = tb_null;
    int fd              = tb_pipefile2fd (w);
#ifdef F_SETNOSIGPIPE
    fcntl (fd, F_SETNOSIGPIPE, 1);
#endif
    input_writer_active= true;
    input_writer       = std::thread ([this, w, fd] () {
      sigset_t sigpipe_set;
      sigemptyset (&sigpipe_set);
      sigaddset (&sigpipe_set, SIGPIPE);
      pthread_sigmask (SIG_BLOCK, &sigpipe_set, nullptr);
      fcntl (fd, F_SETFL, fcntl (fd, F_GETFL) | O_NONBLOCK);
      const char* data= input_buffer.data ();
      size_t      len = input_buffer.size ();
      size_t      off = 0;
      while (off < len && !input_writer_stop.load (std::memory_order_acquire)) {
        ssize_t n= write (fd, data + off, len - off);
        if (n > 0) {
          off+= (size_t) n;
          input_bytes_written.store (off, std::memory_order_release);
          continue;
        }
        if (n < 0 && errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR) break;
        struct pollfd pfd = {fd, POLLOUT, 0};
        int           pret= ::poll (&pfd, 1, 50);
        if (pret > 0 && (pfd.revents & (POLLHUP | POLLERR))) break;
      }
      input_bytes_written.store (off, std::memory_order_release);
      tb_pipe_file_exit (w);
    });
#endif
  }

  // 停止并 join 写线程；必须在关闭 stdin 句柄/fd 之前调用。
  void stop_input_writer () {
    if (!input_writer_active) return;
    input_writer_stop.store (true, std::memory_order_release);
#ifdef TB_CONFIG_OS_WINDOWS
    // 尝试取消写线程可能挂起的 WriteFile；input_cancel_handle 是写线程写完时
    // 自关闭的副本，若已被线程 exchange 置空则说明线程已结束，无需取消。
    HANDLE h_c= input_cancel_handle.load (std::memory_order_acquire);
    if (h_c) CancelIoEx (h_c, NULL);
#endif
    if (input_writer.joinable ()) input_writer.join ();
#ifdef TB_CONFIG_OS_WINDOWS
    // 线程结束时已自行关闭副本；若线程因 join 超时未结束仍可能残留，
    // 这里再尝试取走并关闭（exchange 避免双关）。
    HANDLE h_left= input_cancel_handle.exchange (NULL, std::memory_order_acq_rel);
    if (h_left) CloseHandle (h_left);
#endif
    input_writer_active= false;
  }

#ifndef TB_CONFIG_OS_WINDOWS
  static bool pipe_has_buffered_data (int fd) { return ::pipe_has_buffered_data (fd); }
#endif

  void update_activity () { last_activity_time= tb_mclock (); }

  double get_last_activity_time_sec () const { return (double) last_activity_time / 1000.0; }

  double get_idle_seconds () const {
    tb_hong_t now= tb_mclock ();
    if (now > last_activity_time) {
      return (double) (now - last_activity_time) / 1000.0;
    }
    return 0.0;
  }

  ~Subprocess () { close_all (); }

  void close_all () {
    close_pipes ();
    if (process) {
      if (!exited && !detached) {
#ifdef TB_CONFIG_OS_WINDOWS
        if (h_job) {
          TerminateJobObject (h_job, 1);
        }
        tb_process_kill (process);
        if (pid > 0) {
          windows_kill_tree_by_api (pid);
        }
#else
        if (pid > 1) {
          kill (-pid, SIGKILL);
          kill (pid, SIGKILL);
        }
        else if (pid > 0) {
          kill (pid, SIGKILL);
        }
        else {
          tb_process_kill (process);
        }
        // 被停止（T 态）的成员只有 SIGKILL 能立即生效，SIGCONT 会让它
        // 继续跑；先唤醒再回收，避免 wait 无限阻塞。
        kill (-pid, SIGCONT);
        kill (pid, SIGCONT);
#endif
        tb_process_wait (process, &exit_code, -1);
        exited= true;
      }
      tb_process_exit (process);
      process= tb_null;
    }
#ifdef TB_CONFIG_OS_WINDOWS
    if (h_job) {
      CloseHandle (h_job);
      h_job= NULL;
    }
#endif
  }

  void close_pipes () {
    close_stdin ();
    close_stdout ();
    close_stderr ();
    closed= true;
  }

  void close_stdin () {
    stop_input_writer (); // 先 join 写线程，再关闭写端，避免与线程并发关闭
#ifdef TB_CONFIG_OS_WINDOWS
    if (h_in_write) {
      CloseHandle (h_in_write);
      h_in_write= NULL;
    }
#else
    if (in_pipe) {
      tb_pipe_file_exit (in_pipe);
      in_pipe= tb_null;
    }
    if (guarded_stdin_write >= 0) {
      close (guarded_stdin_write);
      guarded_stdin_write= -1;
    }
    if (guarded_stdin_probe >= 0) {
      close (guarded_stdin_probe);
      guarded_stdin_probe= -1;
    }
#endif
  }

  void close_stdout () {
    stdout_eof= true;
#ifdef TB_CONFIG_OS_WINDOWS
    if (h_out_read) {
      CloseHandle (h_out_read);
      h_out_read= NULL;
    }
#else
    if (out_pipe) {
      tb_pipe_file_exit (out_pipe);
      out_pipe= tb_null;
    }
#endif
  }

  void close_stderr () {
    stderr_eof= true;
#ifdef TB_CONFIG_OS_WINDOWS
    if (h_err_read) {
      CloseHandle (h_err_read);
      h_err_read= NULL;
    }
#else
    if (err_pipe) {
      tb_pipe_file_exit (err_pipe);
      err_pipe= tb_null;
    }
#endif
  }

  bool update_status () {
    if (exited) return true;
    if (!process) return false;
    tb_long_t status= -1;
    tb_long_t r     = tb_process_wait (process, &status, 0);
#ifndef TB_CONFIG_OS_WINDOWS
    if (r <= 0) {
      // tbox 对"被信号杀死/被停止"同样返回 -1，这里用原始 wait 状态补齐，
      // 否则上层会把已死亡的子进程当作存活，一直轮询到超时。
      int stop_sig= 0;
      r           = probe_child_status (pid, &status, &stop_sig);
      if (r == 2) {
        resume_or_kill_stopped_child (process, pid, stop_sig, &status);
        r= 1;
      }
    }
#endif
    if (r > 0) {
      exited   = true;
      exit_code= status;
      return true;
    }
    return false;
  }

  bool alive () {
    if (exited) return false;
    update_status ();
    return !exited;
  }

  int poll () {
    if (exited) return 1;
    if (update_status ()) return 1;
    return 0;
  }

  int wait (tb_long_t timeout_ms) {
    if (exited) return 1;
    if (!process) return -1;
    tb_long_t status= -1;
    tb_long_t r     = tb_process_wait (process, &status, timeout_ms);
#ifndef TB_CONFIG_OS_WINDOWS
    if (r <= 0) {
      int       stop_sig= 0;
      tb_long_t pr      = probe_child_status (pid, &status, &stop_sig);
      if (pr == 2) {
        resume_or_kill_stopped_child (process, pid, stop_sig, &status);
        pr= 1;
      }
      if (pr == 1) r= 1;
    }
#endif
    if (r > 0) {
      exited   = true;
      exit_code= status;
      return 1;
    }
    else if (r == 0) {
      return 0;
    }
    else {
      return -1;
    }
  }

  void terminate () {
    if (exited || !process) return;
#ifdef TB_CONFIG_OS_WINDOWS
    tb_process_kill (process);
#else
    if (pid > 1) {
      kill (-pid, SIGTERM);
      kill (pid, SIGTERM);
    }
    else if (pid > 0) {
      kill (pid, SIGTERM);
    }
#endif
  }

  void kill_proc () {
    if (exited || !process) return;
#ifdef TB_CONFIG_OS_WINDOWS
    if (h_job) {
      TerminateJobObject (h_job, 1);
    }
    tb_process_kill (process);
    if (pid > 0) {
      windows_kill_tree_by_api (pid);
    }
#else
    if (pid > 1) {
      kill (-pid, SIGKILL);
      kill (pid, SIGKILL);
    }
    else if (pid > 0) {
      kill (pid, SIGKILL);
    }
    else {
      tb_process_kill (process);
    }
#endif
  }

  size_t write_stdin (const char* data, size_t len) {
    if (input_writer_active) return 0; // stdin 归 :input 写线程所有
#ifdef TB_CONFIG_OS_WINDOWS
    if (!h_in_write) return 0;
    size_t total  = 0;
    DWORD  written= 0;
    while (len > 0) {
      if (!WriteFile (h_in_write, data, (DWORD) len, &written, NULL) || written == 0) break;
      data+= written;
      len-= written;
      total+= written;
    }
    return total;
#else
    if (!in_pipe) return 0;
    int    fd   = tb_pipefile2fd (in_pipe);
    size_t total= 0;
    while (len > 0) {
      ssize_t n= write (fd, data, len);
      if (n <= 0) {
        if (errno == EINTR) continue;
        break;
      }
      data+= n;
      len-= n;
      total+= n;
    }
    return total;
#endif
  }

  int fill_buffer (bool is_err, int timeout_ms= 100) {
    string& buf= is_err ? stderr_buffer : stdout_buffer;
    bool&   eof= is_err ? stderr_eof : stdout_eof;
    if (eof) return 0;

#ifdef TB_CONFIG_OS_WINDOWS
    HANDLE h= is_err ? h_err_read : h_out_read;
    if (!h) {
      eof= true;
      return 0;
    }
    DWORD avail= 0;
    if (!PeekNamedPipe (h, NULL, 0, NULL, &avail, NULL)) {
      eof= true;
      return 0;
    }
    if (avail > 0) {
      char  tmp[65536];
      DWORD to_read= (std::min) ((DWORD) sizeof (tmp), avail);
      DWORD n      = 0;
      if (ReadFile (h, tmp, to_read, &n, NULL) && n > 0) {
        buf.append (tmp, n);
        update_activity ();
        return (int) n;
      }
      else {
        eof= true;
        return 0;
      }
    }
    else {
      if (update_status ()) {
        // 进程刚退出时，退出前瞬间 flush 的数据可能尚未出现在本次 Peek 结果
        // 中：退出后再确认一次，避免置 EOF 时丢弃管道中的尾数据（与 POSIX
        // 分支退出后的 final read 语义对齐）。进程句柄 signaled 时其 stdio
        // 缓冲已全部写入内核管道，二次 Peek 即可覆盖
        if (!PeekNamedPipe (h, NULL, 0, NULL, &avail, NULL)) {
          eof= true;
          return 0;
        }
        if (avail > 0) {
          char  tmp[65536];
          DWORD to_read= (std::min) ((DWORD) sizeof (tmp), avail);
          DWORD n      = 0;
          if (ReadFile (h, tmp, to_read, &n, NULL) && n > 0) {
            buf.append (tmp, n);
            update_activity ();
            return (int) n;
          }
        }
        eof= true;
        return 0;
      }
      return -1;
    }
#else
    tb_pipe_file_ref_t p= is_err ? err_pipe : out_pipe;
    if (!p) {
      eof= true;
      return 0;
    }
    int           fd= tb_pipefile2fd (p);
    struct pollfd pfd;
    pfd.fd     = fd;
    pfd.events = POLLIN;
    pfd.revents= 0;
    int pret   = ::poll (&pfd, 1, timeout_ms);
    if (pret > 0) {
      char    tmp[65536];
      ssize_t n= read (fd, tmp, sizeof (tmp));
      if (n > 0) {
        buf.append (tmp, n);
        update_activity ();
        return (int) n;
      }
      else if (n == 0) {
        eof= true;
        return 0;
      }
      else if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) {
        return -1;
      }
      else {
        eof= true;
        return 0;
      }
    }
    else if (pret == 0) {
      if (update_status ()) {
        char tmp[65536];
        fcntl (fd, F_SETFL, fcntl (fd, F_GETFL) | O_NONBLOCK);
        ssize_t n= read (fd, tmp, sizeof (tmp));
        if (n > 0) {
          buf.append (tmp, n);
          update_activity ();
          return (int) n;
        }
        eof= true;
        return 0;
      }
      return -1;
    }
    else {
      if (errno == EINTR) return -1;
      eof= true;
      return 0;
    }
#endif
  }

  std::pair<string, bool> read_chunk (bool is_err, size_t max_bytes) {
    string& buf= is_err ? stderr_buffer : stdout_buffer;
    bool&   eof= is_err ? stderr_eof : stdout_eof;

    while (buf.empty () && !eof) {
      int r= fill_buffer (is_err, 200);
      if (r == 0) break;
      if (r < 0) {
        if (update_status ()) {
          int r2= fill_buffer (is_err, 50);
          if (r2 <= 0) {
            eof= true;
            break;
          }
        }
      }
    }

    if (!buf.empty ()) {
      size_t take= (std::min) (max_bytes, buf.size ());
      string res = buf.substr (0, take);
      buf.erase (0, take);
      update_activity ();
      return {res, false};
    }
    return {"", true};
  }

  std::pair<string, bool> read_line (bool is_err) {
    string& buf= is_err ? stderr_buffer : stdout_buffer;
    bool&   eof= is_err ? stderr_eof : stdout_eof;

    while (true) {
      size_t pos= buf.find ('\n');
      if (pos != string::npos) {
        string line= buf.substr (0, pos);
        if (!line.empty () && line.back () == '\r') {
          line.pop_back ();
        }
        buf.erase (0, pos + 1);
        update_activity ();
        return {line, false};
      }
      if (eof) {
        if (!buf.empty ()) {
          string line= buf;
          if (!line.empty () && line.back () == '\r') line.pop_back ();
          buf.clear ();
          update_activity ();
          return {line, false};
        }
        return {"", true};
      }
      int r= fill_buffer (is_err, 200);
      if (r == 0) {
        if (!buf.empty ()) {
          string line= buf;
          if (!line.empty () && line.back () == '\r') line.pop_back ();
          buf.clear ();
          update_activity ();
          return {line, false};
        }
        return {"", true};
      }
    }
  }

  bool is_eof (bool is_err) {
    string& buf= is_err ? stderr_buffer : stdout_buffer;
    bool&   eof= is_err ? stderr_eof : stdout_eof;
    return eof && buf.empty ();
  }

  int poll_io (int timeout_ms) {
    if (is_eof (false) && is_eof (true)) return -1;
    if (!stdout_buffer.empty () && !stderr_buffer.empty ()) return 3;
    if (!stdout_buffer.empty ()) return 1;
    if (!stderr_buffer.empty ()) return 2;

#ifdef TB_CONFIG_OS_WINDOWS
    ULONGLONG deadline= GetTickCount64 () + (timeout_ms < 0 ? 50 : timeout_ms);
    for (;;) {
      bool out_avail= false, err_avail= false;
      if (!stdout_eof && h_out_read) {
        DWORD avail= 0;
        if (PeekNamedPipe (h_out_read, NULL, 0, NULL, &avail, NULL)) {
          if (avail > 0) out_avail= true;
        }
        else {
          stdout_eof= true;
        }
      }
      if (!stderr_eof && h_err_read) {
        DWORD avail= 0;
        if (PeekNamedPipe (h_err_read, NULL, 0, NULL, &avail, NULL)) {
          if (avail > 0) err_avail= true;
        }
        else {
          stderr_eof= true;
        }
      }
      if (out_avail || err_avail) update_activity ();
      if (out_avail && err_avail) return 3;
      if (out_avail) return 1;
      if (err_avail) return 2;
      if (stdout_eof && stderr_eof) return -1;
      // 与 POSIX 路径的 poll(timeout) 对齐：在超时窗口内持续轮询，
      // 避免 Windows 下首次探测无数据时立刻返回 0 造成竞态。
      if (timeout_ms == 0) break;
      if (GetTickCount64 () >= deadline) break;
      if (update_status () && !stdout_eof && !stderr_eof) {
        // 进程已退出但管道尚未关闭时，继续探测至超时，等待收尾数据。
      }
      Sleep (5);
    }
    if (update_status ()) {
      if (stdout_eof && stderr_eof) return -1;
    }
    return 0;
#else
    struct pollfd pfds[2];
    int           nfds   = 0;
    int           out_idx= -1, err_idx= -1;
    if (!stdout_eof && out_pipe) {
      out_idx              = nfds++;
      pfds[out_idx].fd     = tb_pipefile2fd (out_pipe);
      pfds[out_idx].events = POLLIN;
      pfds[out_idx].revents= 0;
    }
    if (!stderr_eof && err_pipe) {
      err_idx              = nfds++;
      pfds[err_idx].fd     = tb_pipefile2fd (err_pipe);
      pfds[err_idx].events = POLLIN;
      pfds[err_idx].revents= 0;
    }
    if (nfds == 0) return -1;

    int pret= ::poll (pfds, nfds, timeout_ms);
    if (pret > 0) {
      bool out_in= false, err_in= false;
      // 管道挂断（写端关闭）不等于还有数据可读：此时若管道缓冲为空，
      // 说明该流已到达末尾，应置 EOF 标记而不是上报可读事件。
      if (out_idx >= 0 && (pfds[out_idx].revents & (POLLIN | POLLHUP | POLLERR))) {
        if (pipe_has_buffered_data (pfds[out_idx].fd)) {
          out_in= true;
        }
        else {
          stdout_eof= true;
        }
      }
      if (err_idx >= 0 && (pfds[err_idx].revents & (POLLIN | POLLHUP | POLLERR))) {
        if (pipe_has_buffered_data (pfds[err_idx].fd)) {
          err_in= true;
        }
        else {
          stderr_eof= true;
        }
      }
      if (out_in || err_in) {
        update_activity ();
      }
      if (out_in && err_in) return 3;
      if (out_in) return 1;
      if (err_in) return 2;
      if (is_eof (false) && is_eof (true)) return -1;
    }
    if (pret == 0 && update_status ()) {
      if (stdout_eof && stderr_eof) return -1;
    }
    return 0;
#endif
  }
};

static inline bool
is_goldfish_process (s7_scheme* sc, s7_pointer obj) {
  return s7_is_c_object (obj) && s7_c_object_type (obj) == g_process_type_tag;
}

static inline Subprocess*
get_goldfish_process (s7_scheme* sc, s7_pointer obj) {
  return static_cast<Subprocess*> (s7_c_object_value (obj));
}

static void
process_free_c_value (void* val) {
  if (val != nullptr) {
    auto* proc= static_cast<Subprocess*> (val);
    delete proc;
  }
}

static s7_pointer
process_to_string_glue (s7_scheme* sc, s7_pointer args) {
  s7_pointer         self= s7_car (args);
  auto*              proc= static_cast<Subprocess*> (s7_c_object_value (self));
  std::ostringstream oss;
  if (!proc) {
    oss << "#<process: invalid>";
  }
  else {
    proc->update_status ();
    oss << "#<process pid:" << proc->pid << " status:";
    if (proc->exited) {
      oss << "exited(" << proc->exit_code << ")";
    }
    else {
      oss << "running";
    }
    oss << ">";
  }
  return s7_make_string (sc, oss.str ().c_str ());
}

s7_pointer
f_subprocess_run_values (s7_scheme* sc, s7_pointer args) {
  s7_pointer cmd_arg= s7_car (args);
  args              = s7_cdr (args);

  if (!s7_is_string (cmd_arg) && !s7_is_proper_list (sc, cmd_arg)) {
    return subprocess_type_error (sc, "g_subprocess-run-values: command must be a proper list or a string", cmd_arg);
  }

  const char* cwd= nullptr;
  if (s7_is_pair (args) && s7_is_string (s7_car (args))) {
    cwd = s7_string (s7_car (args));
    args= s7_cdr (args);
  }
  else if (s7_is_pair (args)) {
    args= s7_cdr (args);
  }

  s7_pointer env_alist= nullptr;
  if (s7_is_pair (args) && !s7_is_null (sc, s7_car (args)) && s7_car (args) != s7_f (sc)) {
    s7_pointer env_arg= s7_car (args);
    if (!s7_is_pair (env_arg)) {
      return subprocess_type_error (sc, "g_subprocess-run-values: env must be an alist", env_arg);
    }
    if (!s7_is_proper_list (sc, env_arg)) {
      return subprocess_type_error (sc, "g_subprocess-run-values: env must be a proper list", env_arg);
    }
    s7_pointer it= env_arg;
    while (s7_is_pair (it)) {
      s7_pointer item= s7_car (it);
      if (!s7_is_pair (item)) {
        return subprocess_type_error (sc, "g_subprocess-run-values: env element must be a pair", item);
      }
      s7_pointer key_arg= s7_car (item);
      if (!s7_is_string (key_arg)) {
        return subprocess_type_error (sc, "g_subprocess-run-values: env key must be a string", key_arg);
      }
      s7_pointer val_arg= s7_cdr (item);
      if (!s7_is_string (val_arg)) {
        return subprocess_type_error (sc, "g_subprocess-run-values: env value must be a string", val_arg);
      }
      it= s7_cdr (it);
    }
    if (!s7_is_null (sc, it)) {
      return subprocess_type_error (sc, "g_subprocess-run-values: env must be a proper list", env_arg);
    }
    env_alist= env_arg;
    args     = s7_cdr (args);
  }
  else if (s7_is_pair (args)) {
    args= s7_cdr (args);
  }

  vector<string>      env_storage;
  vector<const char*> envp;
  if (env_alist) {
    s7_pointer it= env_alist;
    while (s7_is_pair (it)) {
      s7_pointer item= s7_car (it);
      env_storage.push_back (string (s7_string (s7_car (item))) + "=" + s7_string (s7_cdr (item)));
      it= s7_cdr (it);
    }
    for (auto& s : env_storage) {
      envp.push_back (s.c_str ());
    }
    envp.push_back (nullptr);
  }

  // input 接受 string 或 bytevector（与 process-write-stdin 对齐）；
  // 其余类型由 Scheme 层在派生前拒绝，此处跳过不写。
  const char* input    = nullptr;
  size_t      input_len= 0;
  if (s7_is_pair (args)) {
    s7_pointer input_val= s7_car (args);
    if (s7_is_string (input_val)) {
      input    = s7_string (input_val);
      input_len= s7_string_length (input_val);
    }
    else if (s7_is_byte_vector (input_val)) {
      input    = (const char*) s7_byte_vector_elements (input_val);
      input_len= (size_t) s7_vector_length (input_val);
    }
    args= s7_cdr (args);
  }

  // Scheme 层已由 %check-timeout 校验 :timeout 必须为正实数，但作为防御：
  // 无法识别（非 #f/() 且非数值）的 timeout 不再静默跳过（等价无超时），
  // 否则调用方以为设了超时却可能永久阻塞（#1815）。#f / () 视为未设置。
  tb_long_t timeout_ms= -1;
  if (s7_is_pair (args)) {
    s7_pointer to_arg= s7_car (args);
    if (to_arg != s7_f (sc) && !s7_is_null (sc, to_arg)) {
      if (!s7_is_integer (to_arg) && !s7_is_real (to_arg)) {
        return subprocess_type_error (sc, "g_subprocess-run-values: timeout must be a real number or #f", to_arg);
      }
      tb_long_t ms= (tb_long_t) (s7_number_to_real (sc, to_arg) * 1000.0);
      if (ms < 0) {
        return s7_error (
            sc, s7_make_symbol (sc, "value-error"),
            s7_list (sc, 2, s7_make_string (sc, "g_subprocess-run-values: timeout must be non-negative"), to_arg));
      }
      timeout_ms= ms;
    }
    args= s7_cdr (args);
  }

  redirect_mode stdout_mode= redirect_mode::inherit;
  const char*   stdout_path= nullptr;
  if (s7_is_pair (args)) {
    s7_pointer stdout_val= s7_car (args);
    if (s7_is_symbol (stdout_val)) {
      const char* sym= s7_symbol_name (stdout_val);
      if (strcmp (sym, "capture") == 0) {
        stdout_mode= redirect_mode::capture;
      }
      else if (strcmp (sym, "tee") == 0) {
        stdout_mode= redirect_mode::tee;
      }
      else if (strcmp (sym, "discard") == 0) {
        stdout_mode= redirect_mode::discard;
      }
      else if (strcmp (sym, "inherit") == 0) {
        stdout_mode= redirect_mode::inherit;
      }
    }
    else if (s7_is_string (stdout_val)) {
      stdout_mode= redirect_mode::file;
      stdout_path= s7_string (stdout_val);
    }
    args= s7_cdr (args);
  }

  bool stdout_append= false;
  if (s7_is_pair (args)) {
    s7_pointer stdout_mode_val= s7_car (args);
    if (s7_is_symbol (stdout_mode_val) && strcmp (s7_symbol_name (stdout_mode_val), "append") == 0) {
      stdout_append= true;
    }
    args= s7_cdr (args);
  }

  redirect_mode stderr_mode     = redirect_mode::inherit;
  bool          stderr_to_stdout= false;
  const char*   stderr_path     = nullptr;
  if (s7_is_pair (args)) {
    s7_pointer stderr_val= s7_car (args);
    if (s7_is_symbol (stderr_val)) {
      const char* sym= s7_symbol_name (stderr_val);
      if (strcmp (sym, "stdout") == 0) {
        stderr_to_stdout= true;
      }
      else if (strcmp (sym, "capture") == 0) {
        stderr_mode= redirect_mode::capture;
      }
      else if (strcmp (sym, "tee") == 0) {
        stderr_mode= redirect_mode::tee;
      }
      else if (strcmp (sym, "discard") == 0) {
        stderr_mode= redirect_mode::discard;
      }
      else if (strcmp (sym, "inherit") == 0) {
        stderr_mode= redirect_mode::inherit;
      }
    }
    else if (s7_is_string (stderr_val)) {
      stderr_mode= redirect_mode::file;
      stderr_path= s7_string (stderr_val);
    }
    args= s7_cdr (args);
  }

  bool stderr_append= false;
  if (s7_is_pair (args)) {
    s7_pointer stderr_mode_val= s7_car (args);
    if (s7_is_symbol (stderr_mode_val) && strcmp (s7_symbol_name (stderr_mode_val), "append") == 0) {
      stderr_append= true;
    }
    args= s7_cdr (args);
  }

  const char* stdin_path   = nullptr;
  bool        stdin_null   = false;
  bool        stdin_guard  = false;
  bool        stdin_inherit= false;
  if (s7_is_pair (args)) {
    s7_pointer stdin_val= s7_car (args);
    if (s7_is_symbol (stdin_val) &&
        (strcmp (s7_symbol_name (stdin_val), "null") == 0 || strcmp (s7_symbol_name (stdin_val), "discard") == 0)) {
      stdin_null= true;
    }
    else if (s7_is_symbol (stdin_val) && strcmp (s7_symbol_name (stdin_val), "guard") == 0) {
      stdin_guard= true;
    }
    else if (s7_is_symbol (stdin_val) && strcmp (s7_symbol_name (stdin_val), "inherit") == 0) {
      stdin_inherit= true;
    }
    else if (s7_is_string (stdin_val)) {
      stdin_path= s7_string (stdin_val);
    }
  }

  tb_process_attr_t attr= {tb_null};
  attr.flags            = TB_PROCESS_FLAG_NO_WINDOW | TB_PROCESS_FLAG_DETACH;
  // inherit 模式下子进程需共享父进程控制台以保留 TTY（颜色/行尾），
  // CREATE_NO_WINDOW 会让子进程脱离控制台、isatty 判定失败且输出被吞，
  // 故仅在有重定向（capture/file/discard）时才禁用控制台窗口。
  if (stdout_mode == redirect_mode::inherit && stderr_mode == redirect_mode::inherit)
    attr.flags= TB_PROCESS_FLAG_DETACH;

  if (cwd) attr.curdir= cwd;
  if (!envp.empty ()) attr.envp= (tb_char_t const**) envp.data ();

  bool need_stdout_pipe=
      (stdout_mode == redirect_mode::tee || stdout_mode == redirect_mode::capture) ||
      (stderr_to_stdout && stdout_mode != redirect_mode::file && stdout_mode != redirect_mode::discard);

#ifdef TB_CONFIG_OS_WINDOWS
  HANDLE              h_out_read= NULL, h_out_write= NULL;
  HANDLE              h_err_read= NULL, h_err_write= NULL;
  HANDLE              h_in_read= NULL, h_in_write= NULL;
  SECURITY_ATTRIBUTES sa= {sizeof (SECURITY_ATTRIBUTES), NULL, TRUE};
#else
  tb_pipe_file_ref_t out_pipe[2]= {tb_null};
#endif
  // guarded stdin 读端探测副本（CLOEXEC，仅父进程持有）：跨平台从读端
  // FIONREAD 探测哨兵字节是否被读走，避免误用写端（macOS/BSD 语义不一致）。
  int guarded_stdin_probe= -1;

  if (stdout_mode == redirect_mode::file) {
    attr.outtype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.out.path= stdout_path;
    attr.outmode = TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | (stdout_append ? TB_FILE_MODE_APPEND : TB_FILE_MODE_TRUNC);
  }
  else if (stdout_mode == redirect_mode::discard) {
    attr.outtype= TB_PROCESS_REDIRECT_TYPE_FILEPATH;
#ifdef TB_CONFIG_OS_WINDOWS
    attr.out.path= "NUL";
#else
    attr.out.path= "/dev/null";
#endif
    attr.outmode= TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_TRUNC;
  }
  else if (need_stdout_pipe) {
#ifdef TB_CONFIG_OS_WINDOWS
    CreatePipe (&h_out_read, &h_out_write, &sa, 0);
    SetHandleInformation (h_out_read, HANDLE_FLAG_INHERIT, 0);
    attr.outtype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.out.file= (tb_file_ref_t) h_out_write;
#else
    tb_size_t mode[2]= {TB_PIPE_MODE_RO, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (out_pipe, mode, 0);
    set_pipe_pair_cloexec (out_pipe);
    attr.outtype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.out.pipe= out_pipe[1];
#endif
  }
#ifdef TB_CONFIG_OS_WINDOWS
  else if (stdout_mode == redirect_mode::inherit) {
    // Windows 上 tbox 在无任何重定向 handle 时不继承父进程 std 句柄，
    // 子进程 stdout 会脱离父终端而被吞。这里把父进程 STDOUT 设为可继承
    // 并赋给子进程，使其直通父终端（保留 TTY 颜色与行尾语义）。
    HANDLE h_parent_out= GetStdHandle (STD_OUTPUT_HANDLE);
    if (h_parent_out != INVALID_HANDLE_VALUE && h_parent_out != NULL) {
      SetHandleInformation (h_parent_out, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
      attr.outtype = TB_PROCESS_REDIRECT_TYPE_FILE;
      attr.out.file= (tb_file_ref_t) h_parent_out;
    }
  }
#endif

#ifndef TB_CONFIG_OS_WINDOWS
  tb_pipe_file_ref_t err_pipe[2]= {tb_null};
#endif
  if (stderr_mode == redirect_mode::file) {
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.err.path= stderr_path;
    attr.errmode = TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | (stderr_append ? TB_FILE_MODE_APPEND : TB_FILE_MODE_TRUNC);
  }
  else if (stderr_mode == redirect_mode::discard) {
    attr.errtype= TB_PROCESS_REDIRECT_TYPE_FILEPATH;
#ifdef TB_CONFIG_OS_WINDOWS
    attr.err.path= "NUL";
#else
    attr.err.path= "/dev/null";
#endif
    attr.errmode= TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_TRUNC;
  }
  else if (stderr_to_stdout && stdout_mode == redirect_mode::file) {
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.err.path= stdout_path;
    attr.errmode = TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_APPEND;
  }
#ifdef TB_CONFIG_OS_WINDOWS
  else if (stderr_to_stdout && h_out_write) {
    HANDLE h_err_dup= NULL;
    if (DuplicateHandle (GetCurrentProcess (), h_out_write, GetCurrentProcess (), &h_err_dup, 0, TRUE,
                         DUPLICATE_SAME_ACCESS)) {
      attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILE;
      attr.err.file= (tb_file_ref_t) h_err_dup;
      h_err_write  = h_err_dup;
    }
  }
  else if (stderr_mode == redirect_mode::tee || stderr_mode == redirect_mode::capture) {
    CreatePipe (&h_err_read, &h_err_write, &sa, 0);
    SetHandleInformation (h_err_read, HANDLE_FLAG_INHERIT, 0);
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.err.file= (tb_file_ref_t) h_err_write;
  }
  else if (stderr_mode == redirect_mode::inherit) {
    // 同 stdout：把父进程 STDERR 设为可继承赋给子进程，避免子进程 stderr 脱离终端。
    HANDLE h_parent_err= GetStdHandle (STD_ERROR_HANDLE);
    if (h_parent_err != INVALID_HANDLE_VALUE && h_parent_err != NULL) {
      SetHandleInformation (h_parent_err, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
      attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILE;
      attr.err.file= (tb_file_ref_t) h_parent_err;
    }
  }
#else
  else if (stderr_to_stdout && out_pipe[1]) {
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.err.pipe= out_pipe[1];
  }
  else if (stderr_mode == redirect_mode::tee || stderr_mode == redirect_mode::capture) {
    tb_size_t mode[2]= {TB_PIPE_MODE_RO, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (err_pipe, mode, 0);
    set_pipe_pair_cloexec (err_pipe);
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.err.pipe= err_pipe[1];
  }
#endif

#ifndef TB_CONFIG_OS_WINDOWS
  tb_pipe_file_ref_t in_pipe[2]= {tb_null};
#endif
  if (stdin_path) {
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.in.path= stdin_path;
    attr.inmode = TB_FILE_MODE_RO;
  }
#ifdef TB_CONFIG_OS_WINDOWS
  else if (stdin_inherit) {
    // 'inherit 真直通宿主 stdin（#1816）：同本函数 stdout/stderr 的 inherit
    // 处理，把父进程 STDIN 句柄赋给子进程（tbox 会设可继承并列入
    // PROC_THREAD_ATTRIBUTE_HANDLE_LIST）。此前 'inherit 落入无分支区域被
    // 静默忽略。句柄无效时不重定向，保持 tbox 默认行为。
    HANDLE h_parent_in= GetStdHandle (STD_INPUT_HANDLE);
    if (h_parent_in != INVALID_HANDLE_VALUE && h_parent_in != NULL) {
      attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
      attr.in.file= (tb_file_ref_t) h_parent_in;
    }
  }
  else if (stdin_guard) {
    CreatePipe (&h_in_read, &h_in_write, &sa, 0);
    SetHandleInformation (h_in_write, HANDLE_FLAG_INHERIT, 0);
    attr.intype  = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file = (tb_file_ref_t) h_in_read;
    DWORD written= 0;
    WriteFile (h_in_write, " ", 1, &written, NULL);
  }
#else
  // POSIX：'inherit 不设 attr.intype（保持 NONE）：fork/exec 天然继承父进程
  // fd 0，与 spawn 路径的 inherit 行为一致，无需建管道或重定向。
  else if (stdin_guard) {
    // 哨兵字节管道：子进程实际读取 stdin 后，读端 FIONREAD 探测到哨兵消失。
    // 阻塞读端交给子进程；父进程额外 dup 一份 CLOEXEC 副本用于探测。
    int guard_pipe[2]= {-1, -1};
    if (pipe (guard_pipe) != 0 || write (guard_pipe[1], " ", 1) != 1) {
      if (guard_pipe[0] >= 0) close (guard_pipe[0]);
      if (guard_pipe[1] >= 0) close (guard_pipe[1]);
      return subprocess_type_error (sc, "g_subprocess-run-values: failed to guard stdin", cmd_arg);
    }
    guarded_stdin_probe= dup (guard_pipe[0]);
    if (guarded_stdin_probe < 0 || fcntl (guarded_stdin_probe, F_SETFD, FD_CLOEXEC) != 0) {
      if (guarded_stdin_probe >= 0) close (guarded_stdin_probe);
      close (guard_pipe[0]);
      close (guard_pipe[1]);
      return subprocess_type_error (sc, "g_subprocess-run-values: failed to guard stdin", cmd_arg);
    }
    fcntl (guard_pipe[0], F_SETFD, 0);
    fcntl (guard_pipe[1], F_SETFD, FD_CLOEXEC);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) (intptr_t) (guard_pipe[0] + 1);
    in_pipe[0]  = (tb_pipe_file_ref_t) (intptr_t) (guard_pipe[0] + 1);
    in_pipe[1]  = (tb_pipe_file_ref_t) (intptr_t) (guard_pipe[1] + 1);
  }
#endif
#ifdef TB_CONFIG_OS_WINDOWS
  else if (stdin_null) {
    CreatePipe (&h_in_read, &h_in_write, &sa, 0);
    SetHandleInformation (h_in_write, HANDLE_FLAG_INHERIT, 0);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) h_in_read;
    CloseHandle (h_in_write);
    h_in_write= NULL;
  }
  else if (input) {
    // 仅建管道、保留写端 h_in_write；input 的实际写入推迟到子进程启动后
    // 由独立写线程完成。此前在进程启动前一次性 WriteFile 全部 input，
    // 当 input 超过管道缓冲区（Windows 默认 4KB）时 WriteFile 阻塞等待
    // 读者排空，而子进程尚未创建，导致死锁（如 git log | grep 的 25KB 中间结果）。
    CreatePipe (&h_in_read, &h_in_write, &sa, 0);
    SetHandleInformation (h_in_write, HANDLE_FLAG_INHERIT, 0);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) h_in_read;
  }
#else
  else if (stdin_null) {
    tb_size_t mode[2]= {TB_PIPE_MODE_RO | TB_PIPE_MODE_BLOCK, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (in_pipe, mode, 0);
    set_pipe_pair_cloexec (in_pipe);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.in.pipe= in_pipe[0];
    tb_pipe_file_exit (in_pipe[1]);
    in_pipe[1]= tb_null; // 已关闭，必须置空：末尾失败清理会再关一次，
                         // fd 号被并发线程复用后双重关闭会关错 fd（EBADF）
  }
  else if (input) {
    // 同 Windows：仅建管道、保留写端 in_pipe[1]，写入推迟到子进程启动后
    // 由独立写线程完成，避免大 input 在进程启动前阻塞写死锁。
    tb_size_t mode[2]= {TB_PIPE_MODE_RO | TB_PIPE_MODE_BLOCK, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (in_pipe, mode, 0);
    set_pipe_pair_cloexec (in_pipe);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.in.pipe= in_pipe[0];
  }
#endif

#ifdef TB_CONFIG_OS_WINDOWS
  HANDLE h_job= create_process_job ();
#endif

  tb_process_ref_t process= tb_null;
  {
#ifndef TB_CONFIG_OS_WINDOWS
    ScopedSigpipeDefault    sigpipe_guard;
    ScopedTtySignalsIgnored tty_guard;
#endif
    if (s7_is_string (cmd_arg)) {
      const char* cmd_c= s7_string (cmd_arg);
#ifdef TB_CONFIG_OS_WINDOWS
      process= tb_process_init_cmd (cmd_c, &attr);
#elif !defined(__EMSCRIPTEN__)
      wordexp_t p;
      int       ret= wordexp (cmd_c, &p, 0);
      if (ret == 0 && p.we_wordc > 0) {
        process= tb_process_init (p.we_wordv[0], (tb_char_t const**) p.we_wordv, &attr);
        wordfree (&p);
      }
      else {
        process= tb_process_init_cmd (cmd_c, &attr);
      }
#else
      process= tb_process_init_cmd (cmd_c, &attr);
#endif
    }
    else if (s7_is_pair (cmd_arg)) {
      vector<const char*> argv;
      s7_pointer          p= cmd_arg;
      while (s7_is_pair (p)) {
        s7_pointer item= s7_car (p);
        if (s7_is_string (item)) {
          argv.push_back (s7_string (item));
        }
        p= s7_cdr (p);
      }
      if (!argv.empty ()) {
        argv.push_back (nullptr);
        process= tb_process_init (argv[0], argv.data (), &attr);
      }
    }
  }

#ifdef TB_CONFIG_OS_WINDOWS
  if (process && h_job) {
    assign_process_to_job (h_job, process);
  }
#endif

#ifdef TB_CONFIG_OS_WINDOWS
  if (h_out_write) {
    CloseHandle (h_out_write);
    h_out_write= NULL;
  }
  if (h_err_write) {
    CloseHandle (h_err_write);
    h_err_write= NULL;
  }
  if (h_in_read) {
    CloseHandle (h_in_read);
    h_in_read= NULL;
  }
#else
  if (out_pipe[1]) {
    tb_pipe_file_exit (out_pipe[1]);
    out_pipe[1]= tb_null;
  }
  if (err_pipe[1]) {
    tb_pipe_file_exit (err_pipe[1]);
    err_pipe[1]= tb_null;
  }
  // 父进程关闭 input 读端（已交给子进程），写端 in_pipe[1] 留给写线程。
  if (in_pipe[0]) {
    tb_pipe_file_exit (in_pipe[0]);
    in_pipe[0]= tb_null;
  }
#endif

  string    stdout_str;
  string    stderr_str;
  tb_long_t status= -1;

  // 启动失败与超时区分：-1 仅表示已确认的执行超时；启动失败用 -2 并在
  // stderr 给出原因。此前启动失败也返回 -1，被测试 runner 误报为
  // "timeout 300s, killed"（实际毫秒级返回），掩盖真实故障。
  if (!process) {
    int e     = errno;
    stderr_str= string ("subprocess: failed to start command: ") + strerror (e);
    status    = -2;
  }

  if (process) {
    // 子进程已启动，现在才写 input：独立写线程阻塞写 stdin，主线程同时
    // 排空 stdout/stderr，避免大 input 与输出互相等待的死锁。
    // 写线程写完即关闭写端，使子进程 stdin 收到 EOF。
    std::thread       input_writer;
    std::atomic<bool> input_writer_stop{false};
#ifdef TB_CONFIG_OS_WINDOWS
    // 写线程完成标志与 native_handle 配合 CancelSynchronousIo：取消请求
    // 落在两次 WriteFile 之间时继续重试，直到写线程关闭写端并结束。
    std::atomic<bool> input_writer_done{false};
    // guarded stdin：保留写端供哨兵探测，不走 input 写线程。
    if (input && h_in_write && !stdin_guard) {
      HANDLE h_write= h_in_write;
      h_in_write    = NULL; // 所有权移交写线程
      input_writer  = std::thread ([h_write, input, input_len, &input_writer_stop, &input_writer_done] () {
        size_t off= 0;
        while (off < input_len && !input_writer_stop.load (std::memory_order_acquire)) {
          DWORD want   = (DWORD) (std::min) (input_len - off, (size_t) (1 << 16));
          DWORD written= 0;
          if (!WriteFile (h_write, input + off, want, &written, NULL) || written == 0) break;
          off+= written;
        }
        CloseHandle (h_write);
        input_writer_done.store (true, std::memory_order_release);
      });
    }
#else
    if (input && in_pipe[1] && !stdin_guard) {
      tb_pipe_file_ref_t w= in_pipe[1];
      in_pipe[1]          = tb_null; // 所有权移交写线程
                                     // macOS：write 到 broken pipe 产生的 SIGPIPE 是进程定向投递，内核会
                                     // 选一个未屏蔽的线程（如主线程）执行默认处置杀死整个进程，仅屏蔽
                                     // 写线程不够；对写端 fd 设 F_SETNOSIGPIPE 从源头抑制信号。
#ifdef F_SETNOSIGPIPE
      fcntl (tb_pipefile2fd (w), F_SETNOSIGPIPE, 1);
#endif
      input_writer= std::thread ([w, input, input_len, &input_writer_stop] () {
        // Linux：write 的 SIGPIPE 线程定向，屏蔽本线程即可让 write 返回 EPIPE。
        // 其它线程 spawn 期间 ScopedSigpipeDefault 会把进程级处置临时改为
        // SIG_DFL，若不屏蔽，本线程写 broken pipe 会杀死整个进程
        // （CI 并行跑测试时表现为随机超时/失败）。
        sigset_t sigpipe_set;
        sigemptyset (&sigpipe_set);
        sigaddset (&sigpipe_set, SIGPIPE);
        pthread_sigmask (SIG_BLOCK, &sigpipe_set, nullptr);
        // 非阻塞写 + poll：子进程退出后若孙进程仍持有读端，阻塞 write 会
        // 一直挂起；poll 读端关闭时返回 POLLHUP/POLLERR，stop 标志由主线程
        // 在子进程退出/超时后置位，两者都能及时结束写线程。
        int fd= tb_pipefile2fd (w);
        fcntl (fd, F_SETFL, fcntl (fd, F_GETFL) | O_NONBLOCK);
        size_t off= 0;
        while (off < input_len && !input_writer_stop.load (std::memory_order_acquire)) {
          ssize_t n= write (fd, input + off, input_len - off);
          if (n > 0) {
            off+= (size_t) n;
            continue;
          }
          if (n < 0 && errno != EAGAIN && errno != EINTR) break; // EPIPE 等
          struct pollfd pfd = {fd, POLLOUT, 0};
          int           pret= ::poll (&pfd, 1, 50);
          if (pret > 0 && (pfd.revents & (POLLHUP | POLLERR))) break;
        }
        tb_pipe_file_exit (w);
      });
    }
#endif
    // guarded stdin：哨兵字节是否仍在管道缓冲中；0 字节表示已被子进程读走。
    // 从读端探测副本（guarded_stdin_probe）查询 FIONREAD，跨平台一致。
    auto stdin_marker_consumed= [&] () -> bool {
#ifdef TB_CONFIG_OS_WINDOWS
      if (!h_in_write) return false;
      DWORD avail= 0;
      return PeekNamedPipe (h_in_write, NULL, 0, NULL, &avail, NULL) && avail == 0;
#else
      if (guarded_stdin_probe < 0) return false;
      int avail= 0;
      return ioctl (guarded_stdin_probe, FIONREAD, &avail) == 0 && avail == 0;
#endif
    };

    tb_hong_t start_time= tb_mclock ();
    bool      timed_out = false;
    bool      stdin_read= false;
    bool      out_open  = need_stdout_pipe;
    bool      err_open  = (stderr_mode == redirect_mode::tee || stderr_mode == redirect_mode::capture);
#ifndef TB_CONFIG_OS_WINDOWS
    if (!out_pipe[0]) out_open= false;
    if (!err_pipe[0]) err_open= false;
#else
    if (!h_out_read) out_open= false;
    if (!h_err_read) err_open= false;
#endif

    // 流式读取排空循环，防止大输出（如 10MB）管道缓冲区满导致子进程与父进程死锁
    while (out_open || err_open) {
      bool read_any= false;
      if (stdin_guard && stdin_marker_consumed ()) {
        // 哨兵已被读走：立即终止并结算为 -3，不再等输出/超时。
        stdin_read= true;
#ifdef TB_CONFIG_OS_WINDOWS
        if (h_job) TerminateJobObject (h_job, 1);
        tb_process_kill (process);
#else
        {
          tb_int_t p_pid= get_process_pid (process);
          if (p_pid > 1) {
            kill (-p_pid, SIGKILL);
            kill (p_pid, SIGKILL);
            kill (-p_pid, SIGCONT);
            kill (p_pid, SIGCONT);
          }
          else if (p_pid > 0) {
            kill (p_pid, SIGKILL);
            kill (p_pid, SIGCONT);
          }
          else {
            tb_process_kill (process);
          }
        }
#endif
        tb_process_wait (process, &status, -1);
        status   = -3;
        timed_out= true;
        break;
      }
#ifdef TB_CONFIG_OS_WINDOWS
      if (out_open) {
        DWORD avail= 0;
        if (PeekNamedPipe (h_out_read, NULL, 0, NULL, &avail, NULL)) {
          if (avail > 0) {
            char  buf[65536];
            DWORD to_read= (std::min) ((DWORD) sizeof (buf), avail);
            DWORD n      = 0;
            if (ReadFile (h_out_read, buf, to_read, &n, NULL) && n > 0) {
              stdout_str.append (buf, n);
              if (stdout_mode == redirect_mode::tee) {
                fwrite (buf, 1, n, stdout);
                fflush (stdout);
              }
              read_any= true;
            }
          }
        }
        else {
          out_open= false;
        }
      }
      if (err_open) {
        DWORD avail= 0;
        if (PeekNamedPipe (h_err_read, NULL, 0, NULL, &avail, NULL)) {
          if (avail > 0) {
            char  buf[65536];
            DWORD to_read= (std::min) ((DWORD) sizeof (buf), avail);
            DWORD n      = 0;
            if (ReadFile (h_err_read, buf, to_read, &n, NULL) && n > 0) {
              stderr_str.append (buf, n);
              if (stderr_mode == redirect_mode::tee) {
                fwrite (buf, 1, n, stderr);
                fflush (stderr);
              }
              read_any= true;
            }
          }
        }
        else {
          err_open= false;
        }
      }
#else
      struct pollfd pfds[2];
      int           nfds   = 0;
      int           out_idx= -1;
      int           err_idx= -1;
      if (out_open) {
        out_idx              = nfds++;
        pfds[out_idx].fd     = tb_pipefile2fd (out_pipe[0]);
        pfds[out_idx].events = POLLIN;
        pfds[out_idx].revents= 0;
      }
      if (err_open) {
        err_idx              = nfds++;
        pfds[err_idx].fd     = tb_pipefile2fd (err_pipe[0]);
        pfds[err_idx].events = POLLIN;
        pfds[err_idx].revents= 0;
      }
      int pret= ::poll (pfds, nfds, 50);
      if (pret > 0) {
        // 仅 POLLHUP/POLLERR 不代表有数据可读：缓冲为空时是 EOF，直接
        // 置流关闭标志；否则 read 返回 0 而标志不清，排空循环会死循环。
        bool out_eof_now= false;
        bool err_eof_now= false;
        if (out_idx >= 0 && (pfds[out_idx].revents & (POLLIN | POLLHUP | POLLERR))) {
          if (pipe_has_buffered_data (pfds[out_idx].fd)) {
            char    buf[65536];
            ssize_t n= read (pfds[out_idx].fd, buf, sizeof (buf));
            if (n > 0) {
              stdout_str.append (buf, n);
              if (stdout_mode == redirect_mode::tee) {
                fwrite (buf, 1, n, stdout);
                fflush (stdout);
              }
              read_any= true;
            }
            else if (n == 0 || (n < 0 && errno != EAGAIN && errno != EINTR)) {
              out_eof_now= true;
            }
          }
          else {
            out_eof_now= true;
          }
        }
        if (err_idx >= 0 && (pfds[err_idx].revents & (POLLIN | POLLHUP | POLLERR))) {
          if (pipe_has_buffered_data (pfds[err_idx].fd)) {
            char    buf[65536];
            ssize_t n= read (pfds[err_idx].fd, buf, sizeof (buf));
            if (n > 0) {
              stderr_str.append (buf, n);
              if (stderr_mode == redirect_mode::tee) {
                fwrite (buf, 1, n, stderr);
                fflush (stderr);
              }
              read_any= true;
            }
            else if (n == 0 || (n < 0 && errno != EAGAIN && errno != EINTR)) {
              err_eof_now= true;
            }
          }
          else {
            err_eof_now= true;
          }
        }
        if (out_eof_now) {
          tb_pipe_file_exit (out_pipe[0]);
          out_pipe[0]= tb_null;
          out_open   = false;
        }
        if (err_eof_now) {
          tb_pipe_file_exit (err_pipe[0]);
          err_pipe[0]= tb_null;
          err_open   = false;
        }
      }
#endif

      if (timeout_ms >= 0 && (tb_mclock () - start_time >= timeout_ms)) {
#ifdef TB_CONFIG_OS_WINDOWS
        if (h_job) {
          TerminateJobObject (h_job, 1);
        }
        tb_process_kill (process);
        tb_int_t p_pid= get_process_pid (process);
        if (p_pid > 0) {
          windows_kill_tree_by_api (p_pid);
        }
#else
        tb_int_t p_pid= get_process_pid (process);
        if (p_pid > 1) {
          kill (-p_pid, SIGKILL);
          kill (p_pid, SIGKILL);
          kill (-p_pid, SIGCONT);
          kill (p_pid, SIGCONT);
        }
        else if (p_pid > 0) {
          kill (p_pid, SIGKILL);
          kill (p_pid, SIGCONT);
        }
        else {
          tb_process_kill (process);
        }
#endif
        tb_process_wait (process, &status, -1);
        status   = -1;
        timed_out= true;
        break;
      }

      tb_long_t wait_ret= tb_process_wait (process, &status, 0);
#ifndef TB_CONFIG_OS_WINDOWS
      if (wait_ret <= 0) {
        int       stop_sig= 0;
        tb_long_t pr      = probe_child_status (get_process_pid (process), &status, &stop_sig);
        if (pr == 2) {
          // 被 SIGTTIN/SIGTTOU 停止：唤醒让它输出真实错误后回收
          stderr_str+= string ("subprocess: stopped by signal ") + to_string (stop_sig) +
                       " (background terminal access); resumed to let it report its error\n";
          resume_or_kill_stopped_child (process, get_process_pid (process), stop_sig, &status);
          pr= 1;
        }
        if (pr == 1) wait_ret= 1;
      }
#endif
      if (wait_ret > 0) {
        break;
      }

#ifdef TB_CONFIG_OS_WINDOWS
      if (!read_any) Sleep (5);
#endif
    }

#ifdef TB_CONFIG_OS_WINDOWS
    // 子进程退出后回收管道残留数据。必须用 PeekNamedPipe 探测后再读取：
    // 若直接裸 ReadFile，一旦孙进程（被测程序又 spawn 的进程）继承并仍持有
    // 管道写端，ReadFile 会因写端未全部关闭而永久阻塞，导致 run-either 不返
    // 回、整个测试 runner 卡死。Peek 在写端仍开放但缓冲为空时立即返回 avail=0，
    // 据此终止 drain，宁可丢失孙进程后续输出也要避免死锁。
    auto drain_pipe= [&] (HANDLE h_read, std::string& dst, redirect_mode mode, FILE* tee_stream) {
      if (!h_read) return;
      char  buf[65536];
      DWORD n= 0;
      // 至多 drain 一段有界数据，防止异常情况下无限循环。
      for (int guard= 0; guard < 4096; ++guard) {
        DWORD avail= 0;
        if (!PeekNamedPipe (h_read, NULL, 0, NULL, &avail, NULL)) break;
        if (avail == 0) break;
        DWORD to_read= (std::min) ((DWORD) sizeof (buf), avail);
        if (!ReadFile (h_read, buf, to_read, &n, NULL) || n == 0) break;
        dst.append (buf, n);
        if (mode == redirect_mode::tee) {
          fwrite (buf, 1, n, tee_stream);
          fflush (tee_stream);
        }
      }
      CloseHandle (h_read);
    };
    drain_pipe (h_out_read, stdout_str, stdout_mode, stdout);
    h_out_read= NULL;
    drain_pipe (h_err_read, stderr_str, stderr_mode, stderr);
    h_err_read= NULL;
#else
    if (out_pipe[0]) {
      char buf[65536];
      int  fd= tb_pipefile2fd (out_pipe[0]);
      fcntl (fd, F_SETFL, fcntl (fd, F_GETFL) | O_NONBLOCK);
      ssize_t n;
      while ((n= read (fd, buf, sizeof (buf))) > 0) {
        stdout_str.append (buf, n);
        if (stdout_mode == redirect_mode::tee) {
          fwrite (buf, 1, n, stdout);
          fflush (stdout);
        }
      }
      tb_pipe_file_exit (out_pipe[0]);
      out_pipe[0]= tb_null;
    }

    if (err_pipe[0]) {
      char buf[65536];
      int  fd= tb_pipefile2fd (err_pipe[0]);
      fcntl (fd, F_SETFL, fcntl (fd, F_GETFL) | O_NONBLOCK);
      ssize_t n;
      while ((n= read (fd, buf, sizeof (buf))) > 0) {
        stderr_str.append (buf, n);
        if (stderr_mode == redirect_mode::tee) {
          fwrite (buf, 1, n, stderr);
          fflush (stderr);
        }
      }
      tb_pipe_file_exit (err_pipe[0]);
      err_pipe[0]= tb_null;
    }
#endif

    // guarded stdin 且无输出管道时排空循环不执行，这里也需持续探测哨兵。
    if (!timed_out && status == -1) {
      tb_long_t remaining_ms= -1;
      if (timeout_ms >= 0) {
        tb_hong_t elapsed= tb_mclock () - start_time;
        remaining_ms     = (elapsed >= timeout_ms) ? 0 : (tb_long_t) (timeout_ms - elapsed);
      }
      tb_long_t wait_ret= tb_process_wait (process, &status, remaining_ms);
#ifndef TB_CONFIG_OS_WINDOWS
      if (wait_ret <= 0) {
        int       stop_sig= 0;
        tb_long_t pr      = probe_child_status (get_process_pid (process), &status, &stop_sig);
        if (pr == 2) {
          stderr_str+= string ("subprocess: stopped by signal ") + to_string (stop_sig) +
                       " (background terminal access); resumed to let it report its error\n";
          resume_or_kill_stopped_child (process, get_process_pid (process), stop_sig, &status);
          pr= 1;
        }
        if (pr == 1) wait_ret= 1;
      }
#endif
      // guarded stdin：wait 期间哨兵也可能被读走（如子进程 sleep 后才读），
      // 必须在结算退出码前检测，否则 cat 读到哨兵后正常退出被记为成功。
      if (wait_ret > 0 && stdin_guard && stdin_marker_consumed ()) {
        stdin_read= true;
        wait_ret  = 0;
      }
      if (wait_ret == 0) {
#ifdef TB_CONFIG_OS_WINDOWS
        if (h_job) {
          TerminateJobObject (h_job, 1);
        }
        tb_process_kill (process);
        tb_int_t p_pid= get_process_pid (process);
        if (p_pid > 0) {
          windows_kill_tree_by_api (p_pid);
        }
#else
        tb_int_t p_pid= get_process_pid (process);
        if (p_pid > 1) {
          kill (-p_pid, SIGKILL);
          kill (p_pid, SIGKILL);
          kill (-p_pid, SIGCONT);
          kill (p_pid, SIGCONT);
        }
        else if (p_pid > 0) {
          kill (p_pid, SIGKILL);
          kill (p_pid, SIGCONT);
        }
        else {
          tb_process_kill (process);
        }
#endif
        tb_process_wait (process, &status, -1);
        status= stdin_read ? -3 : -1;
      }
    }
    // 子进程退出但孙进程仍持有 stdin 读端时，Windows 的同步 WriteFile
    // 可能继续阻塞；join 前必须显式取消，否则 stop 标志无法被写线程观察到。
    input_writer_stop.store (true, std::memory_order_release);
#ifdef TB_CONFIG_OS_WINDOWS
    if (input_writer.joinable ()) {
      HANDLE writer_thread= (HANDLE) input_writer.native_handle ();
      while (!input_writer_done.load (std::memory_order_acquire)) {
        CancelSynchronousIo (writer_thread);
        if (!input_writer_done.load (std::memory_order_acquire)) Sleep (1);
      }
    }
#endif
    if (input_writer.joinable ()) input_writer.join ();
    tb_process_exit (process);
  }
#ifdef TB_CONFIG_OS_WINDOWS
  if (h_job) {
    CloseHandle (h_job);
    h_job= NULL;
  }
#endif
#ifdef TB_CONFIG_OS_WINDOWS
  if (h_out_read) CloseHandle (h_out_read);
  if (h_err_read) CloseHandle (h_err_read);
  // 进程启动失败时写线程未启动，补关 input 写端避免句柄泄漏。
  if (h_in_write) {
    CloseHandle (h_in_write);
    h_in_write= NULL;
  }
#else
  if (in_pipe[1]) {
    tb_pipe_file_exit (in_pipe[1]);
    in_pipe[1]= tb_null;
  }
  if (guarded_stdin_probe >= 0) {
    close (guarded_stdin_probe);
    guarded_stdin_probe= -1;
  }
#endif

  s7_pointer out_s7 = s7_make_string_with_length (sc, stdout_str.data (), (s7_int) stdout_str.size ());
  s7_pointer err_s7 = s7_make_string_with_length (sc, stderr_str.data (), (s7_int) stderr_str.size ());
  s7_pointer code_s7= s7_make_integer (sc, (s7_int) status);
  return s7_values (sc, s7_cons (sc, out_s7, s7_cons (sc, err_s7, s7_cons (sc, code_s7, s7_nil (sc)))));
}

s7_pointer
f_process_p (s7_scheme* sc, s7_pointer args) {
  return s7_make_boolean (sc, is_goldfish_process (sc, s7_car (args)));
}

s7_pointer
f_subprocess_spawn (s7_scheme* sc, s7_pointer args) {
  s7_pointer cmd_arg   = s7_car (args);
  s7_pointer cwd_arg   = s7_cadr (args);
  s7_pointer env_arg   = s7_caddr (args);
  s7_pointer stdin_arg = s7_cadddr (args);
  s7_pointer tail      = s7_cddddr (args); // (stdout stderr [input])
  s7_pointer stdout_arg= s7_car (tail);
  s7_pointer stderr_arg= s7_cadr (tail);
  s7_pointer input_arg = s7_f (sc);
  if (s7_is_pair (s7_cdr (s7_cdr (tail)))) input_arg= s7_car (s7_cdr (s7_cdr (tail)));
  s7_pointer detached_arg= s7_f (sc);
  if (s7_is_pair (s7_cdr (s7_cdr (s7_cdr (tail))))) detached_arg= s7_car (s7_cdr (s7_cdr (s7_cdr (tail))));
  const bool detached= s7_is_boolean (detached_arg) && s7_boolean (sc, detached_arg);

  if (!s7_is_string (cmd_arg) && !s7_is_proper_list (sc, cmd_arg)) {
    return subprocess_type_error (sc, "g_subprocess-spawn: command must be a proper list or a string", cmd_arg);
  }

  const char* cwd= nullptr;
  if (s7_is_string (cwd_arg)) {
    cwd= s7_string (cwd_arg);
  }

  s7_pointer env_alist= nullptr;
  if (!s7_is_null (sc, env_arg) && env_arg != s7_f (sc)) {
    if (!s7_is_proper_list (sc, env_arg)) {
      return subprocess_type_error (sc, "g_subprocess-spawn: env must be a proper list", env_arg);
    }
    s7_pointer it= env_arg;
    while (s7_is_pair (it)) {
      s7_pointer item= s7_car (it);
      if (!s7_is_pair (item)) {
        return subprocess_type_error (sc, "g_subprocess-spawn: env element must be a pair", item);
      }
      s7_pointer key_arg= s7_car (item);
      if (!s7_is_string (key_arg)) {
        return subprocess_type_error (sc, "g_subprocess-spawn: env key must be a string", key_arg);
      }
      s7_pointer val_arg= s7_cdr (item);
      if (!s7_is_string (val_arg)) {
        return subprocess_type_error (sc, "g_subprocess-spawn: env value must be a string", val_arg);
      }
      it= s7_cdr (it);
    }
    env_alist= env_arg;
  }

  vector<string>      env_storage;
  vector<const char*> envp;
  if (env_alist) {
    s7_pointer it= env_alist;
    while (s7_is_pair (it)) {
      s7_pointer item= s7_car (it);
      env_storage.push_back (string (s7_string (s7_car (item))) + "=" + s7_string (s7_cdr (item)));
      it= s7_cdr (it);
    }
    for (auto& s : env_storage) {
      envp.push_back (s.c_str ());
    }
    envp.push_back (nullptr);
  }

  tb_process_attr_t attr= {tb_null};
  attr.flags            = TB_PROCESS_FLAG_NO_WINDOW | TB_PROCESS_FLAG_DETACH;
  if (cwd) attr.curdir= cwd;
  if (!envp.empty ()) attr.envp= (tb_char_t const**) envp.data ();

  bool        stdin_pipe   = false;
  bool        stdin_guard  = false;
  const char* stdin_path   = nullptr;
  bool        stdin_null   = false;
  Subprocess* stdin_process= nullptr;
  if (s7_is_symbol (stdin_arg)) {
    const char* sym= s7_symbol_name (stdin_arg);
    if (strcmp (sym, "pipe") == 0) stdin_pipe= true;
    else if (strcmp (sym, "null") == 0) stdin_null= true;
    else if (strcmp (sym, "guard") == 0) stdin_guard= true;
  }
  else if (s7_is_string (stdin_arg)) {
    stdin_path= s7_string (stdin_arg);
  }
  else if (is_goldfish_process (sc, stdin_arg)) {
    stdin_process= get_goldfish_process (sc, stdin_arg);
  }

  // :input 由独立写线程写入并关闭写端，只与 stdin 管道语义兼容；其余来源
  // （路径 / guard / null / 上游进程）在派生前拒绝，避免静默丢弃输入。
  const char* input    = nullptr;
  size_t      input_len= 0;
  if (s7_is_string (input_arg)) {
    input    = s7_string (input_arg);
    input_len= s7_string_length (input_arg);
  }
  else if (s7_is_byte_vector (input_arg)) {
    input    = (const char*) s7_byte_vector_elements (input_arg);
    input_len= (size_t) s7_vector_length (input_arg);
  }
  else if (input_arg != s7_f (sc) && !s7_is_null (sc, input_arg)) {
    return subprocess_type_error (sc, "g_subprocess-spawn: input must be a string or bytevector", input_arg);
  }
  if (input && !stdin_pipe) {
    return subprocess_type_error (sc, "g_subprocess-spawn: input requires stdin 'pipe", stdin_arg);
  }

  bool        stdout_pipe   = false;
  bool        stdout_discard= false;
  const char* stdout_path   = nullptr;
  if (s7_is_symbol (stdout_arg)) {
    const char* sym= s7_symbol_name (stdout_arg);
    if (strcmp (sym, "pipe") == 0 || strcmp (sym, "capture") == 0) stdout_pipe= true;
    else if (strcmp (sym, "discard") == 0) stdout_discard= true;
  }
  else if (s7_is_string (stdout_arg)) {
    stdout_path= s7_string (stdout_arg);
  }

  bool        stderr_pipe     = false;
  bool        stderr_discard  = false;
  bool        stderr_to_stdout= false;
  const char* stderr_path     = nullptr;
  if (s7_is_symbol (stderr_arg)) {
    const char* sym= s7_symbol_name (stderr_arg);
    if (strcmp (sym, "pipe") == 0 || strcmp (sym, "capture") == 0) stderr_pipe= true;
    else if (strcmp (sym, "stdout") == 0) stderr_to_stdout= true;
    else if (strcmp (sym, "discard") == 0) stderr_discard= true;
  }
  else if (s7_is_string (stderr_arg)) {
    stderr_path= s7_string (stderr_arg);
  }

#ifdef TB_CONFIG_OS_WINDOWS
  // detached：不创建 Job（KILL_ON_JOB_CLOSE 会在宿主退出/GC 时连坐驻留进程）。
  HANDLE              h_job     = detached ? NULL : create_process_job ();
  HANDLE              h_out_read= NULL, h_out_write= NULL;
  HANDLE              h_err_read= NULL, h_err_write= NULL;
  HANDLE              h_in_read= NULL, h_in_write= NULL;
  SECURITY_ATTRIBUTES sa= {sizeof (SECURITY_ATTRIBUTES), NULL, TRUE};
#else
  tb_pipe_file_ref_t out_pipe[2]= {tb_null};
  tb_pipe_file_ref_t err_pipe[2]= {tb_null};
  tb_pipe_file_ref_t in_pipe[2] = {tb_null};
#endif

  // Configure stdout
  if (stdout_path) {
    attr.outtype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.out.path= stdout_path;
    attr.outmode = TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_TRUNC;
  }
  else if (stdout_discard) {
    attr.outtype= TB_PROCESS_REDIRECT_TYPE_FILEPATH;
#ifdef TB_CONFIG_OS_WINDOWS
    attr.out.path= "NUL";
#else
    attr.out.path= "/dev/null";
#endif
    attr.outmode= TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_TRUNC;
  }
  else if (stdout_pipe) {
#ifdef TB_CONFIG_OS_WINDOWS
    CreatePipe (&h_out_read, &h_out_write, &sa, 0);
    SetHandleInformation (h_out_read, HANDLE_FLAG_INHERIT, 0);
    attr.outtype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.out.file= (tb_file_ref_t) h_out_write;
#else
    tb_size_t mode[2]= {TB_PIPE_MODE_RO, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (out_pipe, mode, 0);
    set_pipe_pair_cloexec (out_pipe);
    attr.outtype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.out.pipe= out_pipe[1];
#endif
  }

  // Configure stderr
  if (stderr_path) {
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.err.path= stderr_path;
    attr.errmode = TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_TRUNC;
  }
  else if (stderr_discard) {
    attr.errtype= TB_PROCESS_REDIRECT_TYPE_FILEPATH;
#ifdef TB_CONFIG_OS_WINDOWS
    attr.err.path= "NUL";
#else
    attr.err.path= "/dev/null";
#endif
    attr.errmode= TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_TRUNC;
  }
  else if (stderr_to_stdout && stdout_path) {
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.err.path= stdout_path;
    attr.errmode = TB_FILE_MODE_RW | TB_FILE_MODE_CREAT | TB_FILE_MODE_APPEND;
  }
#ifdef TB_CONFIG_OS_WINDOWS
  else if (stderr_to_stdout && h_out_write) {
    HANDLE h_err_dup= NULL;
    if (DuplicateHandle (GetCurrentProcess (), h_out_write, GetCurrentProcess (), &h_err_dup, 0, TRUE,
                         DUPLICATE_SAME_ACCESS)) {
      attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILE;
      attr.err.file= (tb_file_ref_t) h_err_dup;
      h_err_write  = h_err_dup;
    }
  }
  else if (stderr_pipe) {
    CreatePipe (&h_err_read, &h_err_write, &sa, 0);
    SetHandleInformation (h_err_read, HANDLE_FLAG_INHERIT, 0);
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.err.file= (tb_file_ref_t) h_err_write;
  }
#else
  else if (stderr_to_stdout && out_pipe[1]) {
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.err.pipe= out_pipe[1];
  }
  else if (stderr_pipe) {
    tb_size_t mode[2]= {TB_PIPE_MODE_RO, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (err_pipe, mode, 0);
    set_pipe_pair_cloexec (err_pipe);
    attr.errtype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.err.pipe= err_pipe[1];
  }
#endif

  // Configure stdin
  if (stdin_process) {
    stdin_process->update_status ();
#ifdef TB_CONFIG_OS_WINDOWS
    if (!stdin_process->h_out_read ||
        !DuplicateHandle (GetCurrentProcess (), stdin_process->h_out_read, GetCurrentProcess (), &h_in_read, 0, TRUE,
                          DUPLICATE_SAME_ACCESS)) {
      return subprocess_type_error (sc, "g_subprocess-spawn: failed to connect pipeline stdin", stdin_arg);
    }
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) h_in_read;
#else
    if (!stdin_process->out_pipe) {
      return subprocess_type_error (sc, "g_subprocess-spawn: failed to connect pipeline stdin", stdin_arg);
    }
    int source_fd= tb_pipefile2fd (stdin_process->out_pipe);
    int input_fd = fcntl (source_fd, F_DUPFD_CLOEXEC, 3);
    if (input_fd < 0 || fcntl (input_fd, F_SETFD, 0) != 0 ||
        fcntl (input_fd, F_SETFL, fcntl (input_fd, F_GETFL) & ~O_NONBLOCK) != 0) {
      if (input_fd >= 0) close (input_fd);
      return subprocess_type_error (sc, "g_subprocess-spawn: failed to connect pipeline stdin", stdin_arg);
    }
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) (intptr_t) (input_fd + 1);
    // 用独立、阻塞 fd 作为子进程 stdin；父侧 stdout 读端仍保持非阻塞。
    // 独立 fd 同时避免 infd == STDIN_FILENO 时 tbox dup2 后又 close 的错误。
    in_pipe[0]= (tb_pipe_file_ref_t) (intptr_t) (input_fd + 1);
#endif
  }
  else if (stdin_path) {
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILEPATH;
    attr.in.path= stdin_path;
    attr.inmode = TB_FILE_MODE_RO;
  }
#ifdef TB_CONFIG_OS_WINDOWS
  else if (stdin_null) {
    CreatePipe (&h_in_read, &h_in_write, &sa, 0);
    SetHandleInformation (h_in_write, HANDLE_FLAG_INHERIT, 0);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) h_in_read;
    CloseHandle (h_in_write);
    h_in_write= NULL;
  }
  else if (stdin_pipe || stdin_guard) {
    CreatePipe (&h_in_read, &h_in_write, &sa, 0);
    SetHandleInformation (h_in_write, HANDLE_FLAG_INHERIT, 0);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file= (tb_file_ref_t) h_in_read;
    if (stdin_guard) {
      DWORD written= 0;
      WriteFile (h_in_write, " ", 1, &written, NULL);
    }
  }
#else
  else if (stdin_null) {
    tb_size_t mode[2]= {TB_PIPE_MODE_RO | TB_PIPE_MODE_BLOCK, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (in_pipe, mode, 0);
    set_pipe_pair_cloexec (in_pipe);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.in.pipe= in_pipe[0];
    tb_pipe_file_exit (in_pipe[1]);
    in_pipe[1]= tb_null; // 已关闭置空，避免失败清理双重关闭（fd 复用竞态）
  }
  else if (stdin_pipe) {
    tb_size_t mode[2]= {TB_PIPE_MODE_RO | TB_PIPE_MODE_BLOCK, TB_PIPE_MODE_WO | TB_PIPE_MODE_BLOCK};
    tb_pipe_file_init_pair (in_pipe, mode, 0);
    set_pipe_pair_cloexec (in_pipe);
    attr.intype = TB_PROCESS_REDIRECT_TYPE_PIPE;
    attr.in.pipe= in_pipe[0];
  }
#endif
  int guarded_stdin_write= -1;
  int guarded_stdin_probe= -1;
#ifndef TB_CONFIG_OS_WINDOWS
  if (stdin_guard) {
    int guard_pipe[2]= {-1, -1};
    if (pipe (guard_pipe) != 0 || write (guard_pipe[1], " ", 1) != 1) {
      if (guard_pipe[0] >= 0) close (guard_pipe[0]);
      if (guard_pipe[1] >= 0) close (guard_pipe[1]);
      return subprocess_type_error (sc, "g_subprocess-spawn: failed to guard stdin", stdin_arg);
    }
    // 子进程继承读端 guard_pipe[0]（其 stdin）；父进程额外 dup 一份并设 CLOEXEC，
    // 仅用于探测哨兵字节是否被读走。
    guarded_stdin_probe= dup (guard_pipe[0]);
    if (guarded_stdin_probe < 0 || fcntl (guarded_stdin_probe, F_SETFD, FD_CLOEXEC) != 0) {
      if (guarded_stdin_probe >= 0) close (guarded_stdin_probe);
      close (guard_pipe[0]);
      close (guard_pipe[1]);
      return subprocess_type_error (sc, "g_subprocess-spawn: failed to guard stdin", stdin_arg);
    }
    fcntl (guard_pipe[0], F_SETFD, 0);
    fcntl (guard_pipe[1], F_SETFD, FD_CLOEXEC);
    attr.intype        = TB_PROCESS_REDIRECT_TYPE_FILE;
    attr.in.file       = (tb_file_ref_t) (intptr_t) (guard_pipe[0] + 1);
    guarded_stdin_write= guard_pipe[1];
  }
#endif

  tb_process_ref_t process= tb_null;
  {
#ifndef TB_CONFIG_OS_WINDOWS
    ScopedSigpipeDefault    sigpipe_guard;
    ScopedTtySignalsIgnored tty_guard;
#endif
    if (s7_is_string (cmd_arg)) {
      const char* cmd_c= s7_string (cmd_arg);
#ifdef TB_CONFIG_OS_WINDOWS
      process= tb_process_init_cmd (cmd_c, &attr);
#elif !defined(__EMSCRIPTEN__)
      wordexp_t p;
      int       ret= wordexp (cmd_c, &p, 0);
      if (ret == 0 && p.we_wordc > 0) {
        process= tb_process_init (p.we_wordv[0], (tb_char_t const**) p.we_wordv, &attr);
        wordfree (&p);
      }
      else {
        process= tb_process_init_cmd (cmd_c, &attr);
      }
#else
      process= tb_process_init_cmd (cmd_c, &attr);
#endif
    }
    else if (s7_is_pair (cmd_arg)) {
      vector<const char*> argv;
      s7_pointer          p= cmd_arg;
      while (s7_is_pair (p)) {
        s7_pointer item= s7_car (p);
        if (s7_is_string (item)) {
          argv.push_back (s7_string (item));
        }
        p= s7_cdr (p);
      }
      if (!argv.empty ()) {
        argv.push_back (nullptr);
        process= tb_process_init (argv[0], argv.data (), &attr);
      }
    }
  }

#ifdef TB_CONFIG_OS_WINDOWS
  if (h_out_write) CloseHandle (h_out_write);
  if (h_err_write) CloseHandle (h_err_write);
  if (h_in_read) CloseHandle (h_in_read);
  if (stdin_process && stdin_process->h_out_read) {
    // 后级已复制前级读端，前级不再排空也不应持有该读端。
    HANDLE h                 = stdin_process->h_out_read;
    stdin_process->h_out_read= NULL;
    CloseHandle (h);
  }
#else
  if (out_pipe[1]) tb_pipe_file_exit (out_pipe[1]);
  if (err_pipe[1]) tb_pipe_file_exit (err_pipe[1]);
  if (in_pipe[0]) tb_pipe_file_exit (in_pipe[0]);
  // guard stdin：子进程已继承读端，父进程原始读端必须关闭，避免 fd 泄漏；
  // 探测用 dup 副本（CLOEXEC）已存入 guarded_stdin_probe，不在此处关闭。
  // 失败分支以 owner 变量统一关闭一次，这里同步置 -1 防止末尾再次关闭
  // （fd 号可能被并发线程复用，重复 close 会误关无关资源）。
  int guarded_stdin_read= stdin_guard ? ((int) (intptr_t) attr.in.file - 1) : -1;
  if (guarded_stdin_read >= 0) {
    close (guarded_stdin_read);
    guarded_stdin_read= -1;
  }
  if (stdin_process) {
    // 前级 stdout 已由后级继承；父进程保留的读端必须关闭，否则 EOF 永不到达。
    stdin_process->close_stdout ();
  }
#endif

  if (!process) {
#ifdef TB_CONFIG_OS_WINDOWS
    if (h_job) CloseHandle (h_job);
    if (h_out_read) CloseHandle (h_out_read);
    if (h_err_read) CloseHandle (h_err_read);
    if (h_in_write) CloseHandle (h_in_write);
#else
    if (out_pipe[0]) tb_pipe_file_exit (out_pipe[0]);
    if (err_pipe[0]) tb_pipe_file_exit (err_pipe[0]);
    if (in_pipe[1]) tb_pipe_file_exit (in_pipe[1]);
    if (guarded_stdin_write >= 0) close (guarded_stdin_write);
    if (guarded_stdin_probe >= 0) close (guarded_stdin_probe);
    if (guarded_stdin_read >= 0) close (guarded_stdin_read);
    if (stdin_process) stdin_process->close_stdout ();
#endif
    return subprocess_type_error (sc, "g_subprocess-spawn: failed to start process", cmd_arg);
  }

  auto* sub    = new Subprocess ();
  sub->process = process;
  sub->pid     = get_process_pid (process);
  sub->detached= detached;
  sub->update_activity ();

#ifdef TB_CONFIG_OS_WINDOWS
  assign_process_to_job (h_job, process);
  sub->h_job     = h_job;
  sub->h_out_read= h_out_read;
  sub->h_err_read= h_err_read;
  sub->h_in_write= h_in_write;
  if (!h_out_read) sub->stdout_eof= true;
  if (!h_err_read) sub->stderr_eof= true;
#else
  sub->out_pipe           = out_pipe[0];
  sub->err_pipe           = err_pipe[0];
  sub->in_pipe            = in_pipe[1];
  sub->guarded_stdin_write= guarded_stdin_write;
  sub->guarded_stdin_probe= guarded_stdin_probe;
  if (!out_pipe[0]) sub->stdout_eof= true;
  if (!err_pipe[0]) sub->stderr_eof= true;
#endif

  sub->stdin_guarded= stdin_guard;
  if (input) {
    sub->input_buffer.assign (input, input_len);
    sub->start_input_writer ();
  }

  return s7_make_c_object (sc, g_process_type_tag, sub);
}

s7_pointer
f_subprocess_pid (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-pid: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  return s7_make_integer (sc, proc->pid);
}

s7_pointer
f_subprocess_alive_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-alive?: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  return s7_make_boolean (sc, proc->alive ());
}

s7_pointer
f_subprocess_poll (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-poll: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  if (proc->poll () == 1) {
    return s7_make_integer (sc, proc->exit_code);
  }
  return s7_f (sc);
}

s7_pointer
f_subprocess_wait (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-wait: first argument must be a process", proc_arg);
  }
  tb_long_t timeout_ms= -1;
  if (s7_is_pair (s7_cdr (args))) {
    s7_pointer to_arg= s7_cadr (args);
    if (!s7_is_integer (to_arg)) {
      return subprocess_type_error (sc, "g_subprocess-wait: timeout must be an integer", to_arg);
    }
    timeout_ms= s7_integer (to_arg);
  }

  auto*     proc      = get_goldfish_process (sc, proc_arg);
  tb_hong_t start_time= tb_mclock ();
  while (true) {
    if (proc->stdin_was_read ()) {
      proc->kill_proc ();
      proc->wait (500);
      proc->close_pipes ();
      return s7_error (sc, s7_make_symbol (sc, "stdin-read"),
                       s7_list (sc, 1, s7_make_string (sc, "subprocess read from guarded stdin")));
    }
    tb_long_t wait_ms= timeout_ms;
#ifdef TB_CONFIG_OS_WINDOWS
    if (proc->h_in_write) wait_ms= 10;
#else
    if (proc->guarded_stdin_write >= 0) wait_ms= 10;
#endif
    if (timeout_ms >= 0) {
      tb_hong_t elapsed= tb_mclock () - start_time;
      if (elapsed >= timeout_ms) return s7_f (sc);
      wait_ms= (std::min) (wait_ms, timeout_ms - elapsed);
    }
    int r= proc->wait (wait_ms);
    if (r == 1) {
      if (proc->stdin_was_read ()) continue;
      return s7_make_integer (sc, proc->exit_code);
    }
    if (r < 0) return s7_f (sc);
  }
}

s7_pointer
f_subprocess_stdin_read_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-stdin-read?: argument must be a process", proc_arg);
  }
  return s7_make_boolean (sc, get_goldfish_process (sc, proc_arg)->stdin_was_read ());
}

s7_pointer
f_subprocess_input_written (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-input-written: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  return s7_make_integer (sc, (s7_int) proc->input_bytes_written.load (std::memory_order_acquire));
}

s7_pointer
f_subprocess_terminate (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-terminate: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  proc->terminate ();
  return s7_unspecified (sc);
}

s7_pointer
f_subprocess_kill (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-kill: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  proc->kill_proc ();
  return s7_unspecified (sc);
}

s7_pointer
f_subprocess_close (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-close: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  proc->close_pipes ();
  return s7_unspecified (sc);
}

s7_pointer
f_subprocess_close_stdin (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-close-stdin: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  proc->close_stdin ();
  return s7_unspecified (sc);
}

s7_pointer
f_subprocess_write (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  s7_pointer data_arg= s7_cadr (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "process-write-stdin: first argument must be a process", proc_arg);
  }
  const char* data_ptr= nullptr;
  size_t      data_len= 0;
  if (s7_is_string (data_arg)) {
    data_ptr= s7_string (data_arg);
    data_len= s7_string_length (data_arg);
  }
  else if (s7_is_byte_vector (data_arg)) {
    data_ptr= (const char*) s7_byte_vector_elements (data_arg);
    data_len= (size_t) s7_vector_length (data_arg);
  }
  else {
    return subprocess_type_error (sc, "process-write-stdin: second argument must be a string or bytevector", data_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  if (proc->input_writer_active) {
    return subprocess_type_error (sc, "process-write-stdin: stdin is owned by the :input writer", data_arg);
  }
  size_t written= proc->write_stdin (data_ptr, data_len);
  return s7_make_integer (sc, (s7_int) written);
}

s7_pointer
f_subprocess_read (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-read: first argument must be a process", proc_arg);
  }
  size_t max_bytes= 65536;
  bool   is_err   = false;

  args= s7_cdr (args);
  if (s7_is_pair (args) && s7_is_integer (s7_car (args))) {
    max_bytes= (size_t) s7_integer (s7_car (args));
    args     = s7_cdr (args);
  }
  if (s7_is_pair (args) && s7_is_symbol (s7_car (args))) {
    const char* sym= s7_symbol_name (s7_car (args));
    if (strcmp (sym, "stderr") == 0) is_err= true;
  }

  auto* proc          = get_goldfish_process (sc, proc_arg);
  auto [chunk, is_eof]= proc->read_chunk (is_err, max_bytes);
  if (is_eof) {
    return s7_eof_object (sc);
  }
  return s7_make_string_with_length (sc, chunk.data (), chunk.size ());
}

s7_pointer
f_subprocess_read_line (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-read-line: first argument must be a process", proc_arg);
  }
  bool is_err= false;
  args       = s7_cdr (args);
  if (s7_is_pair (args) && s7_is_symbol (s7_car (args))) {
    const char* sym= s7_symbol_name (s7_car (args));
    if (strcmp (sym, "stderr") == 0) is_err= true;
  }

  auto* proc         = get_goldfish_process (sc, proc_arg);
  auto [line, is_eof]= proc->read_line (is_err);
  if (is_eof) {
    return s7_eof_object (sc);
  }
  return s7_make_string_with_length (sc, line.data (), line.size ());
}

s7_pointer
f_subprocess_poll_io (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-poll-io: first argument must be a process", proc_arg);
  }
  int timeout_ms= 50;
  args          = s7_cdr (args);
  if (s7_is_pair (args) && s7_is_integer (s7_car (args))) {
    timeout_ms= (int) s7_integer (s7_car (args));
  }

  auto* proc= get_goldfish_process (sc, proc_arg);
  int   r   = proc->poll_io (timeout_ms);
  if (r == 1) return s7_make_symbol (sc, "stdout");
  if (r == 2) return s7_make_symbol (sc, "stderr");
  if (r == 3) return s7_make_symbol (sc, "both");
  if (r == -1) return s7_make_symbol (sc, "eof");
  return s7_f (sc);
}

s7_pointer
f_subprocess_eof_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-eof?: first argument must be a process", proc_arg);
  }
  bool is_err= false;
  args       = s7_cdr (args);
  if (s7_is_pair (args) && s7_is_symbol (s7_car (args))) {
    const char* sym= s7_symbol_name (s7_car (args));
    if (strcmp (sym, "stderr") == 0) is_err= true;
  }

  auto* proc= get_goldfish_process (sc, proc_arg);
  return s7_make_boolean (sc, proc->is_eof (is_err));
}

#ifdef TB_CONFIG_OS_WINDOWS
static bool
windows_kill_tree (int pid, bool is_sigkill, int timeout_ms, Subprocess* proc) {
  if (proc && proc->exited) return true;
  if (!is_sigkill && timeout_ms > 0 && proc) {
    int r= proc->wait (timeout_ms);
    if (r == 1) {
      return true;
    }
  }
  if (proc && proc->h_job) {
    TerminateJobObject (proc->h_job, 1);
  }
  if (proc && proc->process) {
    tb_process_kill (proc->process);
  }
  if (pid > 0) {
    windows_kill_tree_by_api (pid);
  }
  // TerminateProcess / TerminateJobObject 是异步请求，句柄稍后才变为 signaled。
  // 必须真正回收进程并写入 exit_code：若只预设 exited=true，wait/poll 会返回
  // 初始值 -1，而 -1 是 run/run-either 的超时哨兵，调用方无法区分「被终止」
  // 与「超时」，也观察不到真实退出码（issue #1864）。有界等待兜底，回收失败
  // 也不把 exited 预设为 true，让后续 wait/poll 继续走真实回收路径。
  if (proc && !proc->exited) {
    proc->wait (1000);
  }
  return true;
}
#else
static bool
posix_kill_tree (int pid, bool is_sigkill, int timeout_ms, Subprocess* proc) {
  if (pid <= 0) return false;
  if (pid == 1) return true;

  int sig= is_sigkill ? SIGKILL : SIGTERM;

  if (pid > 1) {
    kill (-pid, sig);
  }
  kill (pid, sig);
  // SIGTERM 对停止态进程只是挂起待处理，必须先唤醒，否则下面的
  // "仍存活则 SIGKILL" 判定会一直成立，白等 timeout_ms。
  if (!is_sigkill) {
    if (pid > 1) kill (-pid, SIGCONT);
    kill (pid, SIGCONT);
  }

  if (is_sigkill || timeout_ms <= 0) {
    if (!is_sigkill && timeout_ms <= 0) {
      bool group_alive= (pid > 1) && (kill (-pid, 0) == 0 || errno != ESRCH);
      bool main_alive = (kill (pid, 0) == 0 || errno != ESRCH);
      if (group_alive || main_alive) {
        if (pid > 1) kill (-pid, SIGKILL);
        kill (pid, SIGKILL);
      }
    }
    if (proc && !proc->exited) {
      proc->wait (50);
      proc->exited= true;
    }
    return true;
  }

  tb_hong_t start     = tb_mclock ();
  bool      all_exited= false;
  while (tb_mclock () - start < timeout_ms) {
    if (proc) {
      proc->update_status ();
    }
    bool main_alive= false;
    if (proc) {
      main_alive= !proc->exited;
    }
    else {
      int status= 0;
      int r     = waitpid (pid, &status, WNOHANG);
      if (r > 0) {
        main_alive= false;
      }
      else {
        main_alive= (kill (pid, 0) == 0 || errno != ESRCH);
      }
    }

    bool group_alive= false;
    if (pid > 1) {
      group_alive= (kill (-pid, 0) == 0 || errno != ESRCH);
    }

    if (!main_alive && !group_alive) {
      all_exited= true;
      break;
    }
    tb_msleep (20);
  }

  if (!all_exited) {
    if (pid > 1) kill (-pid, SIGKILL);
    kill (pid, SIGKILL);
    tb_msleep (20);
  }

  if (proc && !proc->exited) {
    proc->wait (50);
    proc->exited= true;
  }
  return true;
}
#endif

s7_pointer
f_subprocess_kill_tree (s7_scheme* sc, s7_pointer args) {
  s7_pointer  target= s7_car (args);
  Subprocess* proc  = nullptr;
  int         pid   = -1;

  if (is_goldfish_process (sc, target)) {
    proc= get_goldfish_process (sc, target);
    if (!proc || proc->exited) {
      return s7_t (sc);
    }
    pid= proc->pid;
  }
  else if (s7_is_integer (target)) {
    pid= (int) s7_integer (target);
  }
  else {
    return subprocess_type_error (sc, "g_subprocess-kill-tree: first argument must be a process or integer", target);
  }

  if (pid <= 0) {
    return s7_t (sc);
  }

  bool is_sigkill= true;
  args           = s7_cdr (args);
  if (s7_is_pair (args) && s7_is_symbol (s7_car (args))) {
    const char* sym= s7_symbol_name (s7_car (args));
    if (strcmp (sym, "sigterm") == 0) {
      is_sigkill= false;
    }
  }

  int timeout_ms= 3000;
  if (s7_is_pair (args)) {
    args= s7_cdr (args);
    if (s7_is_pair (args) && s7_is_integer (s7_car (args))) {
      timeout_ms= (int) s7_integer (s7_car (args));
    }
  }

#ifdef TB_CONFIG_OS_WINDOWS
  windows_kill_tree (pid, is_sigkill, timeout_ms, proc);
#else
  posix_kill_tree (pid, is_sigkill, timeout_ms, proc);
#endif

  return s7_t (sc);
}

s7_pointer
f_subprocess_last_activity_time (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-last-activity-time: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  return s7_make_real (sc, proc->get_last_activity_time_sec ());
}

s7_pointer
f_subprocess_idle_seconds (s7_scheme* sc, s7_pointer args) {
  s7_pointer proc_arg= s7_car (args);
  if (!is_goldfish_process (sc, proc_arg)) {
    return subprocess_type_error (sc, "g_subprocess-idle-seconds: argument must be a process", proc_arg);
  }
  auto* proc= get_goldfish_process (sc, proc_arg);
  return s7_make_real (sc, proc->get_idle_seconds ());
}

inline void
glue_define (s7_scheme* sc, const char* name, const char* desc, s7_function f, s7_int required, s7_int optional) {
  s7_pointer cur_env= s7_curlet (sc);
  s7_pointer func   = s7_make_typed_function (sc, name, f, required, optional, false, desc, NULL);
  s7_define (sc, cur_env, s7_make_symbol (sc, name), func);
}

void
glue_subprocess_run_values (s7_scheme* sc) {
  const char* name= "g_subprocess-run-values";
  const char* desc= "(g_subprocess-run-values command cwd env input timeout stdout stdout-mode stderr stderr-mode "
                    "stdin) => (values stdout stderr exit-code)";
  glue_define (sc, name, desc, f_subprocess_run_values, 1, 9);
}

void
glue_subprocess (s7_scheme* sc) {
  if (g_process_type_tag == 0) {
    g_process_type_tag= s7_make_c_type (sc, "process");
    s7_c_type_set_free (sc, g_process_type_tag, process_free_c_value);
    s7_c_type_set_to_string (sc, g_process_type_tag, process_to_string_glue);
  }

  glue_subprocess_run_values (sc);

  glue_define (sc, "g_process?", "(g_process? obj) => boolean", f_process_p, 1, 0);
  glue_define (sc, "g_subprocess-spawn",
               "(g_subprocess-spawn cmd cwd env stdin stdout stderr [input] [detached]) => <process>",
               f_subprocess_spawn, 6, 2);
  glue_define (sc, "g_subprocess-input-written", "(g_subprocess-input-written proc) => integer",
               f_subprocess_input_written, 1, 0);
  glue_define (sc, "g_subprocess-pid", "(g_subprocess-pid proc) => integer", f_subprocess_pid, 1, 0);
  glue_define (sc, "g_subprocess-alive?", "(g_subprocess-alive? proc) => boolean", f_subprocess_alive_p, 1, 0);
  glue_define (sc, "g_subprocess-poll", "(g_subprocess-poll proc) => integer | #f", f_subprocess_poll, 1, 0);
  glue_define (sc, "g_subprocess-wait", "(g_subprocess-wait proc [timeout-ms]) => integer | #f", f_subprocess_wait, 1,
               1);
  glue_define (sc, "g_subprocess-stdin-read?", "(g_subprocess-stdin-read? proc) => boolean", f_subprocess_stdin_read_p,
               1, 0);
  glue_define (sc, "g_subprocess-terminate", "(g_subprocess-terminate proc) => unspecified", f_subprocess_terminate, 1,
               0);
  glue_define (sc, "g_subprocess-kill", "(g_subprocess-kill proc) => unspecified", f_subprocess_kill, 1, 0);
  glue_define (sc, "g_subprocess-kill-tree", "(g_subprocess-kill-tree proc-or-pid [signal] [timeout-ms]) => boolean",
               f_subprocess_kill_tree, 1, 2);
  glue_define (sc, "g_subprocess-close", "(g_subprocess-close proc) => unspecified", f_subprocess_close, 1, 0);
  glue_define (sc, "g_subprocess-close-stdin", "(g_subprocess-close-stdin proc) => unspecified",
               f_subprocess_close_stdin, 1, 0);
  glue_define (sc, "g_subprocess-write", "(g_subprocess-write proc data) => integer", f_subprocess_write, 2, 0);
  glue_define (sc, "g_subprocess-read", "(g_subprocess-read proc [max-bytes] [stream]) => string | eof",
               f_subprocess_read, 1, 2);
  glue_define (sc, "g_subprocess-read-line", "(g_subprocess-read-line proc [stream]) => string | eof",
               f_subprocess_read_line, 1, 1);
  glue_define (sc, "g_subprocess-poll-io", "(g_subprocess-poll-io proc [timeout-ms]) => symbol | #f",
               f_subprocess_poll_io, 1, 1);
  glue_define (sc, "g_subprocess-eof?", "(g_subprocess-eof? proc [stream]) => boolean", f_subprocess_eof_p, 1, 1);
  glue_define (sc, "g_subprocess-last-activity-time", "(g_subprocess-last-activity-time proc) => real",
               f_subprocess_last_activity_time, 1, 0);
  glue_define (sc, "g_subprocess-idle-seconds", "(g_subprocess-idle-seconds proc) => real", f_subprocess_idle_seconds,
               1, 0);
}

} // namespace goldfish
