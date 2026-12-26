/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An assertion macro that a build compiles out through `if constexpr (false)`
// still states what the code relies on, so its condition is assumed when it
// calls and writes nothing. Here a getter with no body returns a `_Nullable`
// pointer and a wrapper's `operator->` asserts that it is not null.
// cpp/pulse-11 compiles this file as C++11, which has no `if constexpr`.

#if __cplusplus >= 201703L

namespace disabled_assert {

[[noreturn]] void fail(const char* msg);
template <bool Fatal>
[[noreturn]] void terminate_on_failure(const char* msg, ...) noexcept;
bool report_failure(const char* msg);
void log_message(const char* msg);
void stall();
bool check(const void* p);

constexpr bool kAssertsEnabled = false;
constexpr bool kEnabledAssertsEnabled = true;

// a common shape of assertion macro: the condition under an explicit cast in
// `__builtin_expect`, a noreturn call on one path of the failure branch only,
// and a statement after the check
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

#define PLAIN_DISABLED_ASSERT(x)   \
  if constexpr (kAssertsEnabled) { \
    if (!(x)) {                    \
      fail(#x);                    \
    }                              \
  }

#define ENABLED_ASSERT(x)                \
  if constexpr (kEnabledAssertsEnabled) { \
    if (!(x)) {                           \
      fail(#x);                           \
    }                                     \
  }

// the failure branch only logs: not an assertion
#define DISABLED_LOG_CHECK(x)      \
  if constexpr (kAssertsEnabled) { \
    if (!(x)) {                    \
      log_message(#x);             \
    }                              \
  }

struct Frame {
  int index;
  void setIndex(int v) { index = v; }
};

struct FrameSlot {
  // no body: Pulse knows only the annotation
  Frame* _Nullable get() const noexcept;
};

int checks;

struct DisabledRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_ASSERT(frame != nullptr);
    return frame;
  }
};

struct ConjunctionRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    PLAIN_DISABLED_ASSERT(frame != nullptr && frame->index >= 0);
    return frame;
  }
};

struct ImplicationRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_ASSERT(frame == nullptr || frame->index >= 0);
    return frame;
  }
};

struct EnabledRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    ENABLED_ASSERT(frame != nullptr);
    return frame;
  }
};

struct CallConditionRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_ASSERT(check(frame));
    return frame;
  }
};

struct SideEffectConditionRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_ASSERT(frame != nullptr && checks++ >= 0);
    return frame;
  }
};

struct LogCheckRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_LOG_CHECK(frame != nullptr);
    return frame;
  }
};

struct OtherPointerRef {
  FrameSlot slot_;
  FrameSlot other_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    auto* other = other_.get();
    DISABLED_ASSERT(other != nullptr);
    return frame;
  }
};

struct OtherConditionRef {
  FrameSlot slot_;
  int depth_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    DISABLED_ASSERT(depth_ >= 0);
    return frame;
  }
};

struct UncheckedRef {
  FrameSlot slot_;
  Frame* operator->() const { return slot_.get(); }
};

struct NotFirstRef {
  FrameSlot slot_;
  Frame* operator->() const {
    auto* frame = slot_.get();
    if constexpr (kAssertsEnabled) {
      log_message("checking the frame");
      if (!(frame != nullptr)) {
        fail("null frame");
      }
    }
    return frame;
  }
};

using int64 = long long;

struct Duration {
  int64 ns;
  explicit constexpr Duration(int64 v) noexcept : ns(v) {}
  static constexpr Duration seconds(float s) noexcept {
    return Duration(static_cast<int64>(s * 1e9));
  }
};

void consume(Duration d);

void disabled_assert_deref_ok(DisabledRef& ref) { ref->setIndex(1); }

// 1.0f / 60 seconds is not a whole number of nanoseconds
void disabled_assert_after_conversion_ok(DisabledRef& ref) {
  consume(Duration::seconds(1.0f / 60.0f));
  ref->setIndex(2);
}

// `frame->index` is read only once `frame != nullptr` is assumed
void disabled_assert_conjunction_ok(ConjunctionRef& ref) { ref->setIndex(3); }

// the assertion allows a null frame
void disabled_assert_implication_bad(ImplicationRef& ref) { ref->setIndex(4); }

void enabled_assert_deref_ok(EnabledRef& ref) { ref->setIndex(5); }

void call_in_assert_condition_bad(CallConditionRef& ref) { ref->setIndex(6); }

void side_effect_in_assert_condition_bad(SideEffectConditionRef& ref) {
  ref->setIndex(7);
}

void disabled_check_not_noreturn_bad(LogCheckRef& ref) { ref->setIndex(8); }

void assert_on_other_pointer_bad(OtherPointerRef& ref) { ref->setIndex(9); }

void other_condition_asserted_bad(OtherConditionRef& ref) {
  ref->setIndex(10);
}

void unchecked_nullable_deref_bad(UncheckedRef& ref) { ref->setIndex(11); }

void discarded_log_not_an_assert_bad(NotFirstRef& ref) { ref->setIndex(12); }

void direct_nullable_get_bad(FrameSlot& slot) { slot.get()->setIndex(13); }

} // namespace disabled_assert

#endif
