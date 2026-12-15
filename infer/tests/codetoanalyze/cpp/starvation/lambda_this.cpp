/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// locks taken in a lambda that captures `this`, called where it is created;
// a_then_b_bad and relock_bad are the direct controls

#include <mutex>
#include <new>

namespace lambda_this {

template <class F>
void call_by_value(F f) {
  f();
}

class Pairs {
 public:
  void a_then_b_bad() {
    std::lock_guard<std::mutex> ga(a_);
    std::lock_guard<std::mutex> gb(b_);
  }

  void b_then_a_bad() {
    std::lock_guard<std::mutex> gb(b_);
    std::lock_guard<std::mutex> ga(a_);
  }

  void c_then_d_inner_in_lambda_bad() {
    std::lock_guard<std::mutex> gc(c_);
    [this] { std::lock_guard<std::mutex> gd(d_); }();
  }

  void d_then_c_bad() {
    std::lock_guard<std::mutex> gd(d_);
    std::lock_guard<std::mutex> gc(c_);
  }

  void e_then_f_in_named_lambda_bad() {
    auto both = [this] {
      std::lock_guard<std::mutex> ge(e_);
      std::lock_guard<std::mutex> gf(f_);
    };
    both();
  }

  void f_then_e_bad() {
    std::lock_guard<std::mutex> gf(f_);
    std::lock_guard<std::mutex> ge(e_);
  }

  // only the receiver of a call to the lambda itself is the captured object: a
  // closure handed to another function stays a local there
  void FN_g_then_h_passed_lambda_bad() {
    std::lock_guard<std::mutex> gg(g_);
    call_by_value([this] { std::lock_guard<std::mutex> gh(h_); });
  }

  void h_then_g_bad() {
    std::lock_guard<std::mutex> gh(h_);
    std::lock_guard<std::mutex> gg(g_);
  }

  void FN_r_then_s_via_helper_bad() {
    locked_by_r([this] { std::lock_guard<std::mutex> gs(s_); });
  }

  void s_then_r_bad() {
    std::lock_guard<std::mutex> gs(s_);
    std::lock_guard<std::mutex> gr(r_);
  }

  void k_then_l_ok() {
    std::lock_guard<std::mutex> gk(k_);
    std::lock_guard<std::mutex> gl(l_);
  }

  void k_then_l_inner_in_lambda_ok() {
    std::lock_guard<std::mutex> gk(k_);
    [this] { std::lock_guard<std::mutex> gl(l_); }();
  }

  void relock_bad() {
    std::lock_guard<std::mutex> g1(m_);
    std::lock_guard<std::mutex> g2(m_);
  }

  void relock_in_lambda_bad() {
    std::lock_guard<std::mutex> g1(n_);
    [this] { std::lock_guard<std::mutex> g2(n_); }();
  }

  void local_object_ok() {
    Pairs other;
    std::lock_guard<std::mutex> gp(p_);
    [&other] { std::lock_guard<std::mutex> gq(other.q_); }();
  }

  void q_then_p_ok() {
    std::lock_guard<std::mutex> gq(q_);
    std::lock_guard<std::mutex> gp(p_);
  }

 private:
  template <class F>
  void locked_by_r(F f) {
    std::lock_guard<std::mutex> gr(r_);
    f();
  }

  std::mutex a_, b_, c_, d_, e_, f_, g_, h_, k_, l_, m_, n_, p_, q_, r_, s_;
};

// a lambda that only reads keeps what the constructor knows about mutex_ptr_
class RelockThroughAliasAfterLambda_bad {
 public:
  RelockThroughAliasAfterLambda_bad() {
    std::lock_guard<std::mutex> first(mutex_);
    mutex_ptr_ = &mutex_;
    if ([this] { return value_; }() >= 0) {
      std::lock_guard<std::mutex> second(*mutex_ptr_);
    }
  }

 private:
  std::mutex mutex_;
  std::mutex* mutex_ptr_;
  int value_ = 0;
};

// a lambda that writes through the captured object may repoint mutex_ptr_
class AliasRepointedInLambda_ok {
 public:
  AliasRepointedInLambda_ok() {
    std::lock_guard<std::mutex> first(mutex_);
    mutex_ptr_ = &mutex_;
    [this] { mutex_ptr_ = &other_; }();
    std::lock_guard<std::mutex> second(*mutex_ptr_);
  }

 private:
  std::mutex mutex_;
  std::mutex other_;
  std::mutex* mutex_ptr_;
};

// the closure called is not the one built here: a nested call on another
// object rebuilds it in place, capturing that object
class RebuiltClosure {
 public:
  void use_rebuilt_receiver_ok(void* replace = nullptr) {
    auto take_lock = [this] { std::lock_guard<std::mutex> inner(mutex_); };
    using Closure = decltype(take_lock);
    if (replace) {
      auto* destination = static_cast<Closure*>(replace);
      destination->~Closure();
      ::new (destination) Closure(take_lock);
      return;
    }
    RebuiltClosure other;
    std::lock_guard<std::mutex> outer(mutex_);
    other.use_rebuilt_receiver_ok(&take_lock);
    take_lock();
  }

 private:
  std::mutex mutex_;
};

// lambdas that write, but not the mutex pointer: the relock stays visible
struct RelockAfterScalarStoreInLambda_bad {
  std::mutex mutex_;
  std::mutex* alias_;
  int value_ = 0;

  RelockAfterScalarStoreInLambda_bad() {
    std::lock_guard<std::mutex> outer(mutex_);
    alias_ = &mutex_;
    [this] { ++value_; }();
    std::lock_guard<std::mutex> relock(*alias_);
  }
};

struct RelockAfterReadOnlyCallInLambda_bad {
  std::mutex mutex_;
  std::mutex* alias_;
  int value_ = 0;

  int read() const { return value_; }

  RelockAfterReadOnlyCallInLambda_bad() {
    std::lock_guard<std::mutex> outer(mutex_);
    alias_ = &mutex_;
    if ([this] { return read(); }() >= 0) {
      std::lock_guard<std::mutex> relock(*alias_);
    }
  }
};

struct RelockAfterIntStoreThroughPointerInLambda_bad {
  std::mutex mutex_;
  std::mutex* alias_;
  int value_ = 0;
  int* member_ptr_ = &value_;

  RelockAfterIntStoreThroughPointerInLambda_bad() {
    std::lock_guard<std::mutex> outer(mutex_);
    alias_ = &mutex_;
    [this] { ++*member_ptr_; }();
    std::lock_guard<std::mutex> relock(*alias_);
  }
};

// the lambda repoints the mutex pointer through another pointer
struct AliasRepointedThroughPointerInLambda_ok {
  std::mutex mutex_;
  std::mutex other_;
  std::mutex* alias_;
  std::mutex** slot_ = &alias_;

  AliasRepointedThroughPointerInLambda_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    alias_ = &mutex_;
    [this] { *slot_ = &other_; }();
    std::lock_guard<std::mutex> distinct(*alias_);
  }
};

// control: the relock through the mutex pointer, without a lambda
struct RelockThroughAliasDirect_bad {
  std::mutex mutex_;
  std::mutex* alias_;

  RelockThroughAliasDirect_bad() {
    std::lock_guard<std::mutex> outer(mutex_);
    alias_ = &mutex_;
    std::lock_guard<std::mutex> relock(*alias_);
  }
};

} // namespace lambda_this
