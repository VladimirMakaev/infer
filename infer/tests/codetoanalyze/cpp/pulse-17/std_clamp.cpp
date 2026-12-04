/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <csignal>
#include <limits>

// distinct unknown functions: repeated calls to one of them return the same value
int clamp_test_capacity();
int clamp_test_found();
int clamp_test_value();
int clamp_test_first();
int clamp_test_second();
int clamp_test_third();
int clamp_test_other();
double clamp_test_ratio();

class ClampedCounter {
 public:
  explicit ClampedCounter(int capacity)
      : capacity_(capacity),
        storage_(capacity > 0 ? new int[capacity]() : nullptr) {}
  ~ClampedCounter() { delete[] storage_; }
  // nothing orders [capacity_] here: the bounds of the clamp are not known
  // to be ordered
  void detect(int found) { count_ = std::clamp(found, 0, capacity_); }
  void detect_one_more(int found) {
    count_ = std::clamp(found, 0, capacity_ + 1);
  }
  int count() const { return count_; }
  const int* storage() const { return storage_; }

 private:
  int capacity_;
  int* storage_;
  int count_ = 0;
};

// the storage is null only when the capacity is 0, and then so is the count;
// the member read in [detect] is not known to be in the range of int, so it is
// not used as a bound
int FP_count_clamped_to_capacity_ok() {
  const int capacity = clamp_test_capacity();
  if (capacity < 0 || capacity > 1000) {
    return 0;
  }
  ClampedCounter counter(capacity);
  counter.detect(clamp_test_found());
  int sum = 0;
  for (int i = 0; i < counter.count(); i++) {
    sum += counter.storage()[i];
  }
  return sum;
}

int count_clamped_above_capacity_bad() {
  const int capacity = clamp_test_capacity();
  if (capacity < 0 || capacity > 1000) {
    return 0;
  }
  ClampedCounter counter(capacity);
  counter.detect_one_more(clamp_test_found());
  int sum = 0;
  for (int i = 0; i < counter.count(); i++) {
    sum += counter.storage()[i];
  }
  return sum;
}

// the storage is null only when nothing is found, and the count is at most the
// number found, whatever the order of the bounds
int count_bounded_by_found_ok() {
  const int found = clamp_test_found();
  if (found < 0 || found > 1000) {
    return 0;
  }
  int* storage = found > 0 ? new int[found]() : nullptr;
  const int count = std::clamp(found, 0, clamp_test_capacity());
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += storage[i];
  }
  delete[] storage;
  return sum;
}

// the count is at most the number found when the bounds are ordered too
int count_at_most_found_ordered_ok() {
  const int found = clamp_test_found();
  const int capacity = clamp_test_capacity();
  if (found < 0 || found > 1000 || capacity < 0 || capacity > 1000) {
    return 0;
  }
  const int count = std::clamp(found, 0, capacity);
  if (count > found) {
    int* p = nullptr;
    return *p;
  }
  return count;
}

int count_above_found_bad() {
  const int found = clamp_test_found();
  if (found < 0 || found > 1000) {
    return 0;
  }
  int* storage = found > 0 ? new int[found]() : nullptr;
  const int count = std::clamp(found + 1, 0, clamp_test_capacity());
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += storage[i];
  }
  delete[] storage;
  return sum;
}

int clamp_result_within_bounds_ok() {
  const int x = std::clamp(clamp_test_value(), -5, 5);
  if (x < -5 || x > 5) {
    int* p = nullptr;
    return *p;
  }
  return x;
}

int clamp_result_reaches_upper_bound_bad() {
  const int x = std::clamp(clamp_test_other(), -5, 5);
  if (x == 5) {
    int* p = nullptr;
    return *p;
  }
  return x;
}

int clamp_known_values_ok() {
  const int below = std::clamp(-7, 0, 10);
  const int above = std::clamp(42, 0, 10);
  const int within = std::clamp(3, 0, 10);
  if (below != 0 || above != 10 || within != 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// one disjunct per call: the error is still found with three calls
int three_clamps_bad() {
  const int x = std::clamp(clamp_test_first(), 0, 10);
  const int y = std::clamp(clamp_test_second(), 0, 10);
  const int z = std::clamp(clamp_test_third(), 0, 10);
  if (x == 5 && y == 5 && z == 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int repeated_clamp_value_ok(int v, int lo, int hi) {
  const int a = std::clamp(v, lo, hi);
  const int b = std::clamp(v, lo, hi);
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int changed_input_clamp_values_bad() {
  int v = clamp_test_first();
  const int a = std::clamp(v, 0, 10);
  v = clamp_test_second();
  const int b = std::clamp(v, 0, 10);
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// taking the address of the result keeps the returned reference: not modelled
int selected_pointer_can_be_lo_bad(int v) {
  int lo = 0;
  int hi = 10;
  if (&std::clamp(v, lo, hi) == &lo) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct ClampValues {
  int v;
  int lo;
  int hi;
};

int selected_field_after_writes_bad(int v) {
  ClampValues vals{v, 0, 10};
  const int* r = &std::clamp(vals.v, vals.lo, vals.hi);
  vals.v = vals.lo = vals.hi = 42;
  if (*r == 42) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int deref_before_clamp(const int* p, int lo, int hi) {
  const int v = *p;
  return std::clamp(v, lo, hi);
}

int deref_before_ordered_clamp_bad() {
  return deref_before_clamp(nullptr, 0, 10);
}

// the null dereference happens before the call that would get reversed bounds
int deref_before_reversed_clamp_bad() {
  return deref_before_clamp(nullptr, 10, 0);
}

enum class Reordered { Lower = 0, Input = 1, Upper = 2 };

bool operator<(Reordered a, Reordered b) {
  auto rank = [](Reordered x) {
    return x == Reordered::Input ? -1 : static_cast<int>(x);
  };
  return rank(a) < rank(b);
}

// an enumeration can have its own order: not modelled
int enum_non_numeric_order_bad() {
  if (std::clamp(Reordered::Input, Reordered::Lower, Reordered::Upper) ==
      Reordered::Lower) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int deleted_referent_read_bad() {
  int* p = new int(5);
  delete p;
  return std::clamp(*p, 0, 10);
}

// the returned reference can be one of the temporaries, destroyed at the end
// of the declaration
int FN_dangling_clamp_temporary_bad() {
  const int& r = std::clamp(clamp_test_value(), 0, 10);
  return r;
}

// floating-point types are not modelled
int FP_clamp_double_within_bounds_ok() {
  const double d = std::clamp(clamp_test_ratio(), 0.0, 1.0);
  if (d > 1.0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the operands are read as values of the template type
int unsigned_view_input_bad() {
  int raw = -1;
  const unsigned& v = reinterpret_cast<const unsigned&>(raw);
  const unsigned r = std::clamp(v, 0u, 10u);
  if (r == 10u) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int unsigned_char_view_input_bad() {
  signed char raw = -1;
  const unsigned char& v = reinterpret_cast<const unsigned char&>(raw);
  const unsigned char lo = 0;
  const unsigned char hi = 10;
  const unsigned char r = std::clamp(v, lo, hi);
  if (r == 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

volatile std::sig_atomic_t clamp_sample;

void clamp_handle_signal(int) { clamp_sample = 7; }

void clamp_install_handler() { std::signal(SIGINT, clamp_handle_signal); }

// the final read of a volatile result can see a new value: not modelled
int volatile_within_initial_hi_bad() {
  clamp_sample = 5;
  const volatile std::sig_atomic_t lo = 0;
  const volatile std::sig_atomic_t& hi = clamp_sample;
  const volatile std::sig_atomic_t v = 20;
  const int a = std::clamp(v, lo, hi);
  if (a != 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

static_assert(std::numeric_limits<float>::is_iec559 && sizeof(float) == 4,
              "binary32 float");
static_assert(__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__, "little endian");

// the first byte of 1.0f is 0, not the stored value 1
int byte_view_value_bad() {
  const float object = 1.0f;
  const unsigned char& byte = reinterpret_cast<const unsigned char&>(object);
  const unsigned char r = std::clamp<unsigned char>(byte, 0, 10);
  if (r == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int byte_view_bound_bad() {
  const float object = 1.0f;
  const unsigned char& lo = reinterpret_cast<const unsigned char&>(object);
  const unsigned char r = std::clamp<unsigned char>(0, lo, 10);
  if (r == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a bitfield read is materialized in an ordinary temporary, and a write to one
// byte of an object is not reflected in its value: such operands are not used
struct ClampBits {
  unsigned v : 4;
};

unsigned bitfield_store_bad() {
  ClampBits bits{};
  bits.v = 16;
  const auto r = std::clamp(bits.v, 0u, 16u);
  if (r == 0) {
    unsigned* p = nullptr;
    return *p;
  }
  return r;
}

unsigned bitfield_initializer_bad() {
  ClampBits bits{16};
  const auto r = std::clamp(bits.v, 0u, 16u);
  if (r == 0) {
    unsigned* p = nullptr;
    return *p;
  }
  return r;
}

static_assert(sizeof(int) == 4, "32-bit int");

int high_byte_write_bad() {
  int v = 0;
  reinterpret_cast<unsigned char*>(&v)[1] = 1;
  const auto r = std::clamp(v, 0, 1000);
  if (r == 256) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

struct ClampWhole {
  int threshold;
};

int field_high_byte_write_bad() {
  ClampWhole w{0};
  reinterpret_cast<unsigned char*>(&w.threshold)[1] = 1;
  const auto r = std::clamp(0, w.threshold, 1000);
  if (r == 256) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

int high_byte_write_reference_bound_bad(const int& hi) {
  if (hi < 256) {
    return 0;
  }
  int v = 0;
  reinterpret_cast<unsigned char*>(&v)[1] = 1;
  const auto r = std::clamp(v, 0, hi);
  if (r == 256) {
    int* p = nullptr;
    return *p;
  }
  return r;
}
