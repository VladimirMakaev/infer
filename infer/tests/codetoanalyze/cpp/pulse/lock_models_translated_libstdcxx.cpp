/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// libstdc++ as captured when its header bodies are translated: the guard's body is analysed and
// calls the mutex's lock(). Only std::lock_guard<std::timed_mutex> is instantiated here, so its body
// does not reach lock_models_libstdcxx.cpp. The lock() below has an effect only so that the test
// can see whether the guard's body ran.
namespace std {
class timed_mutex {
 public:
  int* owner;
  void lock() { *owner = 1; }
  void unlock() {}
};

template <class M>
class lock_guard {
 public:
  explicit lock_guard(M& m) : device_(m) { device_.lock(); }
  ~lock_guard() { device_.unlock(); }

 private:
  M& device_;
};
} // namespace std

namespace lock_models_translated_libstdcxx {

void translated_lock_guard_body_bad() {
  std::timed_mutex m;
  m.owner = nullptr;
  std::lock_guard<std::timed_mutex> guard(m);
}

} // namespace lock_models_translated_libstdcxx
