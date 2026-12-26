/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cfenv>
#include <chrono>
#include <csignal>
#include <cstddef>
#include <functional>
#include <iterator>
#include <optional>
#include <string>

#pragma STDC FENV_ACCESS ON

// The library operations on std::chrono values are not translated, so they are unknown calls. The
// constructors, count, time_since_epoch, arithmetic, comparisons and casts of integral durations
// and of steady or system clock time points read and produce objects that hold only integers: the
// same operation on the same integers must give the same result. Other numbers, clock reads,
// floating-point conversions, volatile inputs and other library calls may give another one.
namespace numeric_value_call {

using Clock = std::chrono::steady_clock;
using Time = Clock::time_point;
constexpr auto kWindow = std::chrono::milliseconds(300);

struct Target {
  std::string name;
  int id = 0;
};

struct Tap {
  Target target;
  Time seenAt;
};

class Holder {
 public:
  const Target* pick(Time now) const noexcept {
    if (target_) {
      return &*target_;
    }
    return tap_ && now - tap_->seenAt < kWindow ? &tap_->target : nullptr;
  }

  std::optional<Tap> tap_;
  std::optional<Target> target_;
};

// the repeated call makes the same window test as the checked one
int repeat_after_check_ok(Holder& h, Time now) {
  if (h.target_) {
    return -1;
  }
  if (!h.pick(now)) {
    return 0;
  }
  return h.pick(now)->id;
}

int repeat_after_target_reset_ok(Holder& h, Time now) {
  h.target_.reset();
  if (!h.pick(now)) {
    return 0;
  }
  return h.pick(now)->id;
}

int cached_after_check_ok(Holder& h, Time now) {
  if (h.target_) {
    return -1;
  }
  const Target* t = h.pick(now);
  if (!t) {
    return 0;
  }
  return t->id;
}

// both members are emptied between the calls: the repeat is null
int repeat_after_reset_bad(Holder& h, Time now) {
  if (h.target_) {
    return -1;
  }
  if (!h.pick(now)) {
    return 0;
  }
  h.target_.reset();
  h.tap_.reset();
  return h.pick(now)->id;
}

// a later time can fall outside the window
int repeat_at_later_time_bad(Holder& h, Time now) {
  if (h.target_) {
    return -1;
  }
  if (!h.pick(now)) {
    return 0;
  }
  return h.pick(now + std::chrono::seconds(1))->id;
}

int same_window_test_twice_ok(Time now, Time seen) {
  int* p = nullptr;
  if (!(now - seen < kWindow)) {
    return 0;
  }
  if (!(now - seen < kWindow)) {
    return *p;
  }
  return 1;
}

int same_count_twice_ok(Time now, Time seen) {
  int* p = nullptr;
  if ((now - seen).count() >= 300) {
    return 0;
  }
  if ((now - seen).count() >= 300) {
    return *p;
  }
  return 1;
}

// FP: a copy is the result of a skipped constructor, a fresh value not known to equal its source
int FP_copied_time_ok(Time now, Time seen) {
  int* p = nullptr;
  const Time copy = now;
  if (!(copy - seen < kWindow)) {
    return 0;
  }
  if (!(now - seen < kWindow)) {
    return *p;
  }
  return 1;
}

int other_time_test_bad(Time now, Time other, Time seen) {
  int* p = nullptr;
  if (!(now - seen < kWindow)) {
    return 0;
  }
  if (!(other - seen < kWindow)) {
    return *p;
  }
  return 1;
}

// two clock reads have no input: they stay independent
int clock_reads_differ_bad() {
  int* p = nullptr;
  const Time a = Clock::now();
  const Time b = Clock::now();
  if (a != b) {
    return *p;
  }
  return 0;
}

int clock_counts_differ_bad() {
  int* p = nullptr;
  if (Clock::now().time_since_epoch().count() != Clock::now().time_since_epoch().count()) {
    return *p;
  }
  return 0;
}

using Millis = std::chrono::duration<long long, std::milli>;

static int live = 42;

static int* lookup_unless_one(const Millis& a) {
  if (a.count() == 1) {
    return nullptr;
  }
  return &live;
}

static int deref_lookup(const Millis& a) { return *lookup_unless_one(a); }

// the test on the count in the helper stays a condition on the caller's duration
int checked_before_helper_ok(const Millis& a) {
  if (a.count() == 1) {
    return 0;
  }
  return deref_lookup(a);
}

static int values[] = {0, 0};

struct IndexIterator {
  using value_type = int;
  using pointer = const int*;
  using reference = const int&;
  using difference_type = std::ptrdiff_t;
  using iterator_category = std::input_iterator_tag;

  int index;
  reference operator*() const { return values[index]; }
  pointer operator->() const { return &values[index]; }
  IndexIterator& operator++() {
    ++index;
    return *this;
  }
  IndexIterator operator++(int) {
    auto old = *this;
    ++*this;
    return old;
  }
  bool operator==(IndexIterator other) const { return index == other.index; }
  bool operator!=(IndexIterator other) const { return !(*this == other); }
};

struct IsPositive {
  bool operator()(int x) const { return x > 0; }
};

// a generic algorithm reads memory through its arguments: its calls are not tied
int algorithm_reads_memory_bad() {
  values[0] = 0;
  if (std::any_of(IndexIterator{0}, IndexIterator{2}, IsPositive{})) {
    return 0;
  }
  values[0] = 1;
  if (std::any_of(IndexIterator{0}, IndexIterator{2}, IsPositive{})) {
    int* p = nullptr;
    return *p;
  }
  return 1;
}

static long long offset;

struct RepInput {
  long long value;
  operator long long() const { return value + offset; }
};

// constructing a duration from a class runs the conversion of that class: not tied
int duration_from_class_bad() {
  const RepInput value{0};
  offset = 0;
  if (Millis(value).count() != 0) {
    return 0;
  }
  offset = 1;
  if (Millis(value).count() != 0) {
    int* p = nullptr;
    return *p;
  }
  return 1;
}

using Wide = std::chrono::duration<double>;
using Narrow = std::chrono::duration<float>;

// a floating-point conversion depends on the rounding mode: not tied
int rounding_mode_changes_count_bad() {
  const Wide input(16777217.0);
  if (std::fesetround(FE_DOWNWARD) != 0) {
    return 0;
  }
  const Narrow down = std::chrono::duration_cast<Narrow>(input);
  if (down.count() == 16777218.0f) {
    return 0;
  }
  if (std::fesetround(FE_UPWARD) != 0) {
    return 0;
  }
  const Narrow up = std::chrono::duration_cast<Narrow>(input);
  if (up.count() == 16777218.0f) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

static volatile std::sig_atomic_t ticks = 0;

static void set_tick(int) { ticks = 1; }

// a volatile count can change between two constructions: not tied
int volatile_changes_count_bad() {
  ticks = 0;
  if (std::signal(SIGUSR1, set_tick) == SIG_ERR) {
    return 0;
  }
  const Millis before(ticks);
  if (before.count() == 1) {
    return 0;
  }
  std::raise(SIGUSR1);
  const Millis after(ticks);
  if (after.count() == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a reference wrapper does not change the duration: the second test repeats the first
int ref_keeps_count_ok(Millis& value) {
  if (value.count() != 1) {
    return 0;
  }
  (void)std::ref(value);
  if (value.count() == 1) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

void observe(Millis& value);

int observer_keeps_count_ok(Millis& value) {
  if (value.count() != 1) {
    return 0;
  }
  observe(value);
  if (value.count() == 1) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

} // namespace numeric_value_call
