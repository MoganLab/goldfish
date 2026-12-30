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
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
// License for the specific language governing permissions and limitations
// under the License.
//

#ifndef LIII_GO_HPP
#define LIII_GO_HPP

#include "s7.h"
#include <atomic>
#include <condition_variable>
#include <deque>
#include <functional>
#include <map>
#include <memory>
#include <mutex>
#include <string>
#include <utility>
#include <vector>

namespace goldfish {

class GoldfishChannel;
class GoGate;

enum class GFValueType {
  Nil,
  Boolean,
  Integer,
  Real,
  Character,
  String,
  Symbol,
  Pair,
  Vector,
  ByteVector,
  Channel,
  Eof,
  Ref,
  Let,
  Undefined
};

struct GFValue {
  GFValueType                                  type      = GFValueType::Undefined;
  size_t                                       node_id   = 0;
  size_t                                       ref_id    = 0;
  bool                                         bool_val  = false;
  s7_int                                       int_val   = 0;
  s7_double                                    double_val= 0.0;
  uint32_t                                     char_val  = 0;
  std::string                                  str_val;
  std::shared_ptr<std::pair<GFValue, GFValue>> pair_val;
  std::shared_ptr<std::vector<GFValue>>        vec_val;
  std::shared_ptr<const std::vector<uint8_t>>  bytevec_val;
  std::shared_ptr<GoldfishChannel>             chan_val;
};

// S7 pointer <-> GFValue conversion
bool       s7_to_gfvalue (s7_scheme* sc, s7_pointer obj, GFValue& out, std::string& err_msg);
s7_pointer gfvalue_to_s7 (s7_scheme* sc, const GFValue& val);

// 显式工作栈逐层释放深层 GFValue 树（pair/vector 链），避免析构递归溢出栈
// （Windows 默认线程栈 1MB，十万层深的结构递归析构会崩溃）
void gfvalue_destroy_deep (GFValue& root);

// select wait-set：可同时挂到多个 channel 的等待者。
// 整个 select 共享一个原子状态机，保证所有分支合起来至多完成一次交付：
//   Pending → Committing → Selected（有对端或自身探测抢到 CAS 后提交唯一命中）
//   Pending → Cancelled（超时、非阻塞未命中或异常退出时取消，之后拒绝一切交付）
// 锁顺序约束（必须严格遵守，避免死锁）：
//   1. 需要同时锁定多个 channel 时，只能通过 GoldfishChannel::MultiLock
//      按统一地址顺序加锁，禁止按业务分支顺序手工多锁。
//   2. 持有 channel->mtx 的线程绝不获取其他 channel 锁（多锁场景由 MultiLock
//      在进入临界区前一次按序拿齐），只可通过 wake_mtx 修改 ready 并唤醒 cv。
//   3. wake_mtx 为叶锁：持有 wake_mtx 时绝不获取 channel->mtx。
struct SelectWaiter {
  enum State {
    Pending   = 0,
    Committing= 1,
    Selected  = 2,
    Cancelled = 3,
  };

  std::mutex              wake_mtx;
  std::condition_variable cv;
  std::atomic<bool>       ready{false};
  std::atomic<int>        state{Pending};
  int                     winner_kind  = -1; // 0=recv, 1=send（仅在 Selected 后由读取方读取）
  int                     winner_index = -1;
  int                     winner_status= 0; // 对应 RecvStatus / SendStatus 底层值（0=Ok, 1=Closed）

  // 协程级挂起唤醒：绑定与消费均在 wake_mtx 保护下进行。
  // arm_wakeup 原子检查 ready/state 后绑定本轮 (fiber_gate, fiber_gate_id)；
  // wake_and_notify 消费该绑定（取出后立即置回 -1）并 fire 一次，保证同一轮
  // 挂起至多产生一次 gate 事件；重入 step 探测或 finish 收尾时解除旧绑定，
  // 使自身提交与完成后的定时器到期不再产生残留唤醒。
  std::shared_ptr<GoGate> fiber_gate;
  int64_t                 fiber_gate_id= -1;

  // 前置：调用方不持有 wake_mtx（内部加锁）。
  // 原子地检查「自 step() 清除 ready 以来无新唤醒且仍为 Pending」并绑定 gate。
  // 返回 false 表示已有未消费的就绪通知或已进入提交/终态，调用方应立即重新探测。
  bool arm_wakeup (std::shared_ptr<GoGate> gate, int64_t id) {
    std::lock_guard<std::mutex> lk (wake_mtx);
    if (ready.load (std::memory_order_relaxed) || state.load (std::memory_order_acquire) != Pending) {
      return false;
    }
    fiber_gate   = std::move (gate);
    fiber_gate_id= id;
    return true;
  }

  // 解除当前 gate 绑定（内部加锁，调用方不得持有 wake_mtx），用于收尾。
  void disarm_wakeup () {
    std::lock_guard<std::mutex> lk (wake_mtx);
    fiber_gate.reset ();
    fiber_gate_id= -1;
  }

  // CAS Pending → Committing：成功者独占本次 select 的提交权，在持有
  // channel 锁内完成数据搬运并写好 winner_* 后调用 finish_commit。
  bool try_begin_commit () {
    int expected= Pending;
    return state.compare_exchange_strong (expected, Committing, std::memory_order_acq_rel, std::memory_order_acquire);
  }

  // 自身探测未匹配到对端时释放 Committing 令牌，重新允许后续配对。
  void release_claim () { state.store (Pending, std::memory_order_release); }

  void finish_commit (int kind, int index, int status_val) {
    winner_kind  = kind;
    winner_index = index;
    winner_status= status_val;
    state.store (Selected, std::memory_order_release);
    wake_and_notify ();
  }

  // CAS Pending → Cancelled。若返回 false 说明已有线程正在提交或已提交，
  // 调用方需通过 try_finish / state 等待并读取 Selected 结果而非直接报超时。
  bool cancel () {
    int  expected= Pending;
    bool ok= state.compare_exchange_strong (expected, Cancelled, std::memory_order_acq_rel, std::memory_order_acquire);
    if (ok) wake_and_notify ();
    return ok;
  }

  // 仅由持有 Committing 令牌的 select_impl 线程在超时/非阻塞退出时调用。
  void cancel_claimed () {
    int expected= Committing;
    state.compare_exchange_strong (expected, Cancelled, std::memory_order_release, std::memory_order_relaxed);
  }

  void wake_and_notify ();
};

// fiber 跨线程唤醒门闩：计数信号量语义（fire 投入 id，wait 阻塞取出）。
// 事件不丢：fire 出的 id 攒在队列里，直到被 wait/try_wait 消费。
// on_fire 回调用于事件驱动联动：gate fire 时唤醒空闲 worker 进调度器消费事件
class GoGate {
public:
  // 跨会话唯一身份：不同 worker 各自持有独立的 GoGate 实例与本地自增的
  // watcher id，交接完成状态必须按 (gate uid, id) 区分，避免不同会话复用
  // 相同的整数 id 时互相误判完成。
  uint64_t uid () const { return uid_; }

  void fire (int64_t id) {
    {
      std::lock_guard<std::mutex> lock (mtx);
      fired.push_back (id);
    }
    cv.notify_one ();
    std::function<void ()> cb;
    {
      std::lock_guard<std::mutex> lock (fire_mtx);
      cb= on_fire;
    }
    if (cb) cb (); // 锁外调用，避免回调重入 fire 死锁
  }

  // 设置 fire 通知回调（会话初始化期单线程调用，读取侧加锁保证可见）
  void set_on_fire (std::function<void ()> cb) {
    std::lock_guard<std::mutex> lock (fire_mtx);
    on_fire= std::move (cb);
  }

  int64_t wait () {
    std::unique_lock<std::mutex> lock (mtx);
    cv.wait (lock, [this] () { return !fired.empty (); });
    int64_t id= fired.front ();
    fired.pop_front ();
    return id;
  }

  // 非阻塞取出：队列空立即返回 false（调度器 drain 用，永不 park 线程）
  bool try_wait (int64_t& out) {
    std::lock_guard<std::mutex> lock (mtx);
    if (fired.empty ()) return false;
    out= fired.front ();
    fired.pop_front ();
    return true;
  }

private:
  static uint64_t next_uid () { return ++uid_counter_; }

  uint64_t                            uid_= next_uid ();
  inline static std::atomic<uint64_t> uid_counter_{0};
  std::mutex                          mtx;
  std::condition_variable             cv;
  std::deque<int64_t>                 fired;
  std::mutex                          fire_mtx;
  std::function<void ()>              on_fire;
};

class GoldfishChannel {
public:
  explicit GoldfishChannel (size_t cap= 0) : capacity (cap), closed (false) {}
  ~GoldfishChannel ();

  enum class SendStatus { Ok, Closed, Timeout };

  enum class RecvStatus { Ok, Closed, Timeout };

  // timeout_ms < 0 means infinite wait
  SendStatus send (GFValue val, int64_t timeout_ms= -1);
  RecvStatus recv (GFValue& out, int64_t timeout_ms= -1);
  // 非阻塞接收：等价于 recv (out, 0)
  RecvStatus try_recv (GFValue& out) { return recv (out, 0); }

  // select 支持：原子地"尝试非阻塞操作；不可行则登记等待者"。
  // SelectSendReg / SelectRecvReg 由 select 调用方持有（生命周期覆盖整个 select），
  // 使无缓冲通道上 select 与 select、select 与任意收发方能够直接交接载荷。
  struct SelectSendReg {
    SelectWaiter* w        = nullptr;
    GFValue*      val      = nullptr;
    size_t        index    = 0;
    bool          completed= false;
  };
  struct SelectRecvReg {
    SelectWaiter* w        = nullptr;
    GFValue*      out      = nullptr;
    size_t        index    = 0;
    bool          completed= false;
  };
  // 多 channel 有序加锁 RAII：对传入 channel 去空、去重并按地址排序后依次加锁，
  // 析构时释放全部锁。不同 select 即使分支顺序相反，加锁顺序也完全一致。
  // 非阻塞语义：不提供 try_lock，构造成功后即持有全部锁，析构时统一释放。
  class MultiLock {
  public:
    explicit MultiLock (const std::vector<std::shared_ptr<GoldfishChannel>>& chs);
    ~MultiLock ();
    MultiLock (const MultiLock&)           = delete;
    MultiLock& operator= (const MultiLock&)= delete;

  private:
    std::vector<std::unique_lock<std::mutex>> locks_;
  };

  // 以下 select_*_locked 接口的前置条件：调用方持有本 channel 的 mtx
  // （通常通过持有 MultiLock 保证），且本 select 的 waiter 处于 Committing
  // 状态（由自身持有 Committing 令牌，或由外部配对者持有后调用）。
  // 这些接口自身不再加 mtx 锁，使「探测 + 登记 + 状态翻转」能在所有相关
  // channel 锁保护的同一个临界区内原子完成，彻底消除探测与登记之间的空窗。
  SendStatus select_try_send_locked (SelectSendReg* reg);
  RecvStatus select_try_recv_locked (SelectRecvReg* reg);
  void       select_register_send_locked (SelectSendReg* reg);
  void       select_register_recv_locked (SelectRecvReg* reg);
  void       select_remove_waiter_locked (const SelectWaiter* w);

  // 从本 channel 的 select 队列中摘除属于 w 的所有登记项（自行加 mtx 锁）。
  void select_remove_waiter (SelectWaiter* w);

  // fiber 支持：原子地"尝试非阻塞操作；不可行则登记一次性 watcher，
  // 通道就绪时 watcher 触发 gate->fire(id)（一次性，触发后自动摘除）"
  RecvStatus recv_or_watch (GFValue& out, std::shared_ptr<GoGate> gate, int64_t id);
  SendStatus send_or_watch (GFValue& val, std::shared_ptr<GoGate> gate, int64_t id);

  void   close ();
  bool   is_closed () const;
  size_t get_capacity () const { return capacity; }

private:
  struct RendezvousSender {
    GFValue                 val;
    bool                    completed= false;
    std::condition_variable cv;
  };

  struct RendezvousReceiver {
    GFValue*                out      = nullptr;
    bool                    completed= false;
    std::condition_variable cv;
  };

  // 前置条件：调用方持有 mtx。exclude_w 用于排除同一 select 自身的登记项（防自配对）。
  // 对 try_begin_commit() 失败的 select 登记项只跳过不删除：对端可能正处于
  // Committing 临界区，删除会静默丢失其有效登记并导致后续永久丢失唤醒。
  SendStatus try_send_unlocked (GFValue& val, const SelectWaiter* exclude_w= nullptr);
  RecvStatus try_recv_unlocked (GFValue& out, const SelectWaiter* exclude_w= nullptr);
  void       notify_select_recv_ready (); // 前置：持有 mtx
  void       notify_select_send_ready (); // 前置：持有 mtx

  size_t             capacity; // 0: unbuffered (rendezvous), > 0: buffered
  bool               closed;
  mutable std::mutex mtx;

  // Buffered channel synchronization
  std::condition_variable cv_buf_send;
  std::condition_variable cv_buf_recv;
  std::deque<GFValue>     buffer;

  // Unbuffered channel synchronization (rendezvous queues)
  std::deque<RendezvousSender*>   waiting_senders;
  std::deque<RendezvousReceiver*> waiting_receivers;

  // select wait-set 队列（存调用方持有的 reg 指针；完成交接或被唤醒摘除时
  // 由持有方 select_remove_waiter 兜底清理剩余登记）
  std::deque<SelectRecvReg*> select_recv_entries;
  std::deque<SelectSendReg*> select_send_entries;

  // fiber watcher 队列（一次性，触发即摘除）。
  // - 有缓冲 send watcher 仅作唤醒通知（has_payload=false），缓冲腾出空间或
  //   通道关闭时立即从队列摘除并 fire 一次；被唤醒 fiber 重试若仍竞争失败，
  //   会重新登记，完成发送后不再遗留 watcher 或历史唤醒。
  // - 无缓冲 send watcher 携带待发载荷（has_payload=true），供 recv 侧直接取走
  //   完成 rendezvous：载荷被取走时才从队列摘除并记入 completed_sends。
  struct WatchEntry {
    std::shared_ptr<GoGate> gate;
    int64_t                 id;
    bool                    has_payload= false;
    GFValue                 payload;
  };
  std::deque<WatchEntry> watch_recv_entries;
  std::deque<WatchEntry> watch_send_entries;

  // fiber 交接的完成记账（键为 (gate uid, watcher id)）：
  // - completed_sends：send watcher 的载荷已被取走时置位，send fiber 被唤醒
  //   后以同 id 重试时据此确认完成并消费标记，不再重发载荷。
  // - completed_recvs：send 侧直接把载荷投递给挂起的 recv watcher 时暂存在此，
  //   recv fiber 被唤醒后以同 id 重试时取走载荷并消费标记，保证恰好交付一次。
  using WatchKey= std::pair<uint64_t, int64_t>;
  std::map<WatchKey, bool>    completed_sends;
  std::map<WatchKey, GFValue> completed_recvs;
};

void        set_goldfish_lib_dir (const std::string& dir);
std::string get_goldfish_lib_dir ();
void        add_goldfish_load_paths (s7_scheme* sc, const char* gf_lib);

bool                             is_goldfish_channel (s7_scheme* sc, s7_pointer obj);
std::shared_ptr<GoldfishChannel> get_goldfish_channel (s7_scheme* sc, s7_pointer obj);
s7_pointer                       make_goldfish_channel_object (s7_scheme* sc, std::shared_ptr<GoldfishChannel> ch);

void glue_liii_go (s7_scheme* sc);

} // namespace goldfish

#endif // LIII_GO_HPP
