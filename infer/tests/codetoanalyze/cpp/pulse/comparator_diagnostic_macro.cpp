/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// libc++'s comparator diagnostic spelled through its macro, as in a source unit. The generic
// invocation trait would inspect a key whose class is still being defined, and Clang would then
// no longer see that class's explicit conversion to bool; capture checks the direct call instead.
// comparator_diagnostic_written_out.ii is the same code preprocessed.
namespace comparator_macro {
template <class T, T v>
struct constant {
  static constexpr const T value = v;
};
template <class T, class U>
struct same : constant<bool, false> {};
template <class T>
struct same<T, T> : constant<bool, true> {};
template <class T>
struct no_ref {
  typedef T type;
};
template <class T>
struct no_ref<T&> {
  typedef T type;
};
template <class T>
T&& declval() noexcept;
template <class T>
T&& forward(typename no_ref<T>::type& t) noexcept;
struct not_a_call {
  not_a_call() = delete;
};
template <class F, class... Args>
auto invoke(F&& f, Args&&... args)
    -> decltype(forward<F>(f)(forward<Args>(args)...));
template <class R, class F, class... Args>
struct invokable_r {
  using result = decltype(invoke(declval<F>(), declval<Args>()...));
  static const bool value = !same<result, not_a_call>::value;
};
} // namespace comparator_macro

namespace std {
template <class F, class... Args>
using __invokable = comparator_macro::invokable_r<void, F, Args...>;
#define _LIBCPP_DIAGNOSE_WARNING(...) \
  __attribute__((diagnose_if(__VA_ARGS__, "warning")))
template <class _Tp, class _Compare>
_LIBCPP_DIAGNOSE_WARNING(
    !std::__invokable<_Compare const&, _Tp const&, _Tp const&>::value,
    "the specified comparator type does not provide a const call operator")
int __diagnose_non_const_comparator();
} // namespace std

namespace comparator_macro {
template <class T>
struct Less {
  constexpr bool operator()(const T& x, const T& y) const { return x < y; }
};

template <class Key, class Compare = Less<Key>>
class OrderedSet {
  static_assert(sizeof(std::__diagnose_non_const_comparator<Key, Compare>()),
                "");
  Key* first_ = nullptr;
};

template <class Derived>
class OptionBase {
 protected:
  bool required_ = false;
};

class Option : public OptionBase<Option> {
 public:
  OrderedSet<Option*> needs_{};
  int count_ = 0;
  explicit operator bool() const { return count_ > 0; }
};

// Reported whenever the unit is captured.
void capture_sentinel_bad() {
  int* p = nullptr;
  *p = 1;
}

// CLI11's `(*option) && required`: the explicit conversion decides the branch.
void conversion_true_bad() {
  Option option;
  option.count_ = 1;
  Option* opt = &option;
  if ((*opt) && opt != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

void conversion_false_ok() {
  Option option;
  Option* opt = &option;
  if ((*opt) && opt != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}
} // namespace comparator_macro
