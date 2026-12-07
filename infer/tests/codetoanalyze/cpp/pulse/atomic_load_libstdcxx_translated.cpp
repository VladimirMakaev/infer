/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Mirrors libstdc++'s primary std::atomic template when its bodies are translated: load() and
// store() apply the atomic builtins to the _M_i member, which the constructor model does not
// write. The body has to be analysed rather than replaced by the load model, or the load reads
// the constructor's value and misses the store. Do not include C++ standard headers.
namespace std {

typedef enum memory_order {
  memory_order_relaxed,
  memory_order_consume,
  memory_order_acquire,
  memory_order_release,
  memory_order_acq_rel,
  memory_order_seq_cst
} memory_order;

template <typename _Tp>
struct atomic {
  atomic() noexcept = default;
  atomic(_Tp __i) noexcept : _M_i(__i) {}

  _Tp load(memory_order __m = memory_order_seq_cst) const noexcept {
    _Tp __ret;
    __atomic_load(&_M_i, &__ret, int(__m));
    return __ret;
  }

  void store(_Tp __i, memory_order __m = memory_order_seq_cst) noexcept {
    __atomic_store(&_M_i, &__i, int(__m));
  }

  _Tp _M_i;
};

} // namespace std

namespace atomic_load_libstdcxx_translated {

enum class Flag { Off, On };

void load_after_store_ok() {
  std::atomic<Flag> flag{Flag::Off};
  flag.store(Flag::On);
  int* p = nullptr;
  if (flag.load() != Flag::On) {
    *p = 42;
  }
}

void load_after_store_bad() {
  std::atomic<Flag> flag{Flag::Off};
  flag.store(Flag::On);
  int* p = nullptr;
  if (flag.load() == Flag::On) {
    *p = 42;
  }
}

} // namespace atomic_load_libstdcxx_translated
