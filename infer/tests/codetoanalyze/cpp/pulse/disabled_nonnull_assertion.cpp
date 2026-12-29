/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A getter with no body returns a `_Nullable` pointer, so Pulse gives its
// result a null case. A wrapper's `operator->` asserts that the pointer is not
// null, in an assertion that the build compiles out with `if constexpr`.
// Nothing in the assertion is evaluated, but it is the program saying that the
// pointer is not null there, which discharges the null case that Pulse made up
// from the annotation, and no other null.
// cpp/pulse-11 compiles this file as C++11, which has no `if constexpr`.

namespace disabled_nonnull_assertion {

[[noreturn]] void fail(const char* msg);
void log_message(const char* msg);

struct Frame {
  int index;
  void setIndex(int v) { index = v; }
};

struct FrameSlot {
  // no body: Pulse knows only the annotation
  Frame* _Nullable get() const noexcept;
};

struct UncheckedRef {
  FrameSlot slot_;
  Frame* operator->() const { return slot_.get(); }
};

// a check that the build keeps
struct CheckedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    if (!(frame != nullptr)) {
      fail("null frame");
    }
    return frame;
  }
};

void direct_nullable_get_bad(FrameSlot& slot) { slot.get()->setIndex(1); }

void unchecked_wrapper_deref_bad(UncheckedRef& ref) { ref->setIndex(2); }

void checked_wrapper_deref_ok(CheckedRef& ref) { ref->setIndex(3); }

#if __cplusplus >= 201703L

template <bool Fatal>
[[noreturn]] void terminate_on_failure(const char* msg) noexcept;
bool report_failure(const char* msg);
void stall();

constexpr bool kAssertsEnabled = false;

// a common shape of assertion macro: an explicit cast in `__builtin_expect`,
// a noreturn call on one path of the failure branch, and a statement after the
// check
#define DISABLED_ASSERT(x)                                     \
  if constexpr (kAssertsEnabled) {                             \
    {                                                          \
      if (__builtin_expect(static_cast<bool>((!((x)))), 0)) { \
        ;                                                      \
        if (report_failure(#x)) {                              \
          terminate_on_failure<0>(#x);                         \
        }                                                      \
      }                                                        \
      stall();                                                 \
    }                                                          \
  }

#define PLAIN_DISABLED_ASSERT(x) \
  if constexpr (false) {         \
    if (!(x)) {                  \
      fail(#x);                  \
    }                            \
  }

// the failure branch only logs: this is not an assertion
#define DISABLED_LOG_CHECK(x) \
  if constexpr (false) {      \
    if (!(x)) {               \
      log_message(#x);        \
    }                         \
  }

struct AssertedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_ASSERT(frame != nullptr);
    return frame;
  }
};

struct BareAssertedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    PLAIN_DISABLED_ASSERT(frame);
    return frame;
  }
};

struct ReversedAssertedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    PLAIN_DISABLED_ASSERT(nullptr != frame);
    return frame;
  }
};

// the failure test written as a null test
struct NullTestAssertedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    if constexpr (false) {
      if (frame == nullptr) {
        __builtin_trap();
      }
    }
    return frame;
  }
};

Frame* fetch(const FrameSlot& slot) { return slot.get(); }

struct FetchedAssertedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = fetch(slot_);
    DISABLED_ASSERT(frame != nullptr);
    return frame;
  }
};

struct EnabledAssertRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    if constexpr (true) {
      if (!(frame != nullptr)) {
        fail("null frame");
      }
    }
    return frame;
  }
};

struct MayReturnAssertedRef {
  FrameSlot slot_;
  bool fatal_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    if constexpr (false) {
      if (!(frame != nullptr)) {
        if (fatal_) {
          fail("null frame");
        }
        log_message("null frame");
      }
    }
    return frame;
  }
};

struct LogCheckRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    DISABLED_LOG_CHECK(frame != nullptr);
    return frame;
  }
};

struct OtherPointerRef {
  FrameSlot slot_;
  FrameSlot other_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    Frame* other = other_.get();
    DISABLED_ASSERT(other != nullptr);
    return frame;
  }
};

struct ReloadedRef {
  FrameSlot slot_;
  Frame* operator->() const {
    Frame* frame = slot_.get();
    DISABLED_ASSERT(frame != nullptr);
    frame = slot_.get();
    return frame;
  }
};

Frame* no_frame() { return nullptr; }

using int64 = long long;

struct Duration {
  int64 ns;
  explicit constexpr Duration(int64 v) noexcept : ns(v) {}
  static constexpr Duration seconds(float s) noexcept {
    return Duration(static_cast<int64>(s * 1e9));
  }
};

void consume(Duration d);

void disabled_assert_deref_ok(AssertedRef& ref) { ref->setIndex(4); }

// 1.0f / 60 seconds is not a whole number of nanoseconds
void disabled_assert_after_conversion_ok(AssertedRef& ref) {
  consume(Duration::seconds(1.0f / 60.0f));
  ref->setIndex(5);
}

void unchecked_after_conversion_bad(UncheckedRef& ref) {
  consume(Duration::seconds(1.0f / 60.0f));
  ref->setIndex(6);
}

void bare_disabled_assert_deref_ok(BareAssertedRef& ref) { ref->setIndex(7); }

void reversed_disabled_assert_deref_ok(ReversedAssertedRef& ref) {
  ref->setIndex(8);
}

void null_test_disabled_assert_deref_ok(NullTestAssertedRef& ref) {
  ref->setIndex(17);
}

// the null case comes from the annotation through a helper with a body
void fetched_disabled_assert_deref_ok(FetchedAssertedRef& ref) {
  ref->setIndex(9);
}

void enabled_assert_deref_ok(EnabledAssertRef& ref) { ref->setIndex(10); }

// The failure branch returns unless `fatal_`, so with assertions enabled a null
// frame would still reach the dereference. The assertion is read as the
// program's statement that the pointer is not null all the same.
void FN_disabled_assert_failure_may_return_bad(MayReturnAssertedRef& ref) {
  ref->setIndex(11);
}

void disabled_log_check_deref_bad(LogCheckRef& ref) { ref->setIndex(12); }

void disabled_assert_on_other_pointer_bad(OtherPointerRef& ref) {
  ref->setIndex(13);
}

// the assertion is about the first result only
void disabled_assert_then_reload_bad(ReloadedRef& ref) { ref->setIndex(14); }

// a null that the program produces is not discharged
void disabled_assert_defined_null_bad() {
  Frame* frame = no_frame();
  DISABLED_ASSERT(frame != nullptr);
  frame->setIndex(15);
}

void disabled_assert_known_null_deref_bad() {
  Frame* frame = nullptr;
  PLAIN_DISABLED_ASSERT(frame != nullptr);
  frame->setIndex(16);
}

#endif

} // namespace disabled_nonnull_assertion

#if __cplusplus >= 201703L

// what a compiled-out assertion must not change: every report here is the
// same as without the assertion
namespace disabled_assertion_probes {

[[noreturn]] void fail();
void log_failure();

#define DEBUG_ASSERT(x)                                       \
  if constexpr (false) {                                      \
    if (__builtin_expect(static_cast<bool>(!(x)), 0)) fail(); \
  }

int disabled_assert_known_null_bad() {
  int* p = nullptr;
  DEBUG_ASSERT(p != nullptr);
  return *p;
}

int disabled_assert_other_bug_bad() {
  DEBUG_ASSERT(false);
  int* p = nullptr;
  return *p;
}

int returning_failure_branch_bad(bool fatal) {
  int* p = nullptr;
  if constexpr (false) {
    if (!(p != nullptr)) {
      if (fatal) fail();
      log_failure();
    }
  }
  return *p;
}

int discarded_read_ok() {
  int* p = nullptr;
  DEBUG_ASSERT(*p > 0);
  return 1;
}

int discarded_ternary_ok(bool choose) {
  int* p = nullptr;
  DEBUG_ASSERT(choose ? *p > 0 : true);
  return 1;
}

void always_returns_in_nonfatal_branch_bad() {
  int* p = nullptr;
  if constexpr (false) {
    if (!(p != nullptr)) {
      if (false) fail();
    }
  }
  *p = 1;
}

int enabled_assert_ok() {
  int* p = nullptr;
  if constexpr (true) {
    if (__builtin_expect(static_cast<bool>(!(p != nullptr)), 0)) fail();
  }
  return *p;
}

int checked_else_bad() {
  int* p = nullptr;
  if constexpr (false) {
    if (!(p != nullptr)) fail();
  } else {
    return *p;
  }
  return 0;
}

int bare_pointer_bad() {
  int* p = nullptr;
  DEBUG_ASSERT(p);
  return *p;
}

int integral_nonzero_else_bad() {
  int* p = nullptr;
  int n = 2;
  if constexpr (false) {
    if (static_cast<bool>(!n)) fail();
  } else {
    return *p;
  }
  return 0;
}

int floating_to_integral_bad() {
  int* p = nullptr;
  DEBUG_ASSERT(static_cast<int>(0.5f) == 0);
  return *p;
}

int integral_to_bool_in_comparison_bad() {
  int* p = nullptr;
  int n = 2;
  DEBUG_ASSERT(static_cast<bool>(n) == true);
  return *p;
}

int pointer_to_bool_in_comparison_bad() {
  int* p = nullptr;
  int value = 1;
  int* nonnull = &value;
  DEBUG_ASSERT(static_cast<bool>(nonnull) == true);
  return *p;
}

} // namespace disabled_assertion_probes

#endif
