/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstdint>
#include <vector>

namespace vector_sort_stats {
struct Summary {
  long maximum;
  long minimum;
  long high;
  long upper;
  long middle;
  long lower;
};

Summary summarize(const std::vector<long>& values) {
  Summary result;
  if (values.empty()) {
    return result;
  }
  result.maximum = values.back();
  result.minimum = values.front();
  result.high = values.front();
  result.upper = values.front();
  result.middle = values.front();
  result.lower = values.front();
  return result;
}

template <int Field> long select(const Summary& result) {
  if constexpr (Field == 0) return result.maximum;
  if constexpr (Field == 1) return result.minimum;
  if constexpr (Field == 2) return result.high;
  if constexpr (Field == 3) return result.upper;
  if constexpr (Field == 4) return result.middle;
  if constexpr (Field == 5) return result.lower;
}

template <int Field> long guarded_ranges(std::vector<long>& values) {
  std::int32_t count = static_cast<std::int32_t>(values.size());
  if (count == 0) return 0;
  std::ranges::sort(values);
  return select<Field>(summarize(values));
}

long ranges_maximum_ok(std::vector<long>& values) { return guarded_ranges<0>(values); }
long ranges_minimum_ok(std::vector<long>& values) { return guarded_ranges<1>(values); }
long ranges_high_ok(std::vector<long>& values) { return guarded_ranges<2>(values); }
long ranges_upper_ok(std::vector<long>& values) { return guarded_ranges<3>(values); }
long ranges_middle_ok(std::vector<long>& values) { return guarded_ranges<4>(values); }
long ranges_lower_ok(std::vector<long>& values) { return guarded_ranges<5>(values); }

long no_sort_guard_ok(std::vector<long>& values) {
  if (values.size() == 0) return 0;
  return summarize(values).maximum;
}

long native_size_ranges_ok(std::vector<long>& values) {
  if (values.size() == 0) return 0;
  std::ranges::sort(values);
  return summarize(values).maximum;
}

long std_sort_guard_ok(std::vector<long>& values) {
  if (values.size() == 0) return 0;
  std::sort(values.begin(), values.end());
  return summarize(values).maximum;
}

long iterator_ranges_guard_ok(std::vector<long>& values) {
  if (values.size() == 0) return 0;
  std::ranges::sort(values.begin(), values.end());
  return summarize(values).maximum;
}

long copy_std_sort_guard_ok(const std::vector<long>& input) {
  if (input.size() == 0) return 0;
  auto copy = input;
  std::sort(copy.begin(), copy.end());
  return summarize(copy).maximum;
}

long copy_ranges_guard_ok(std::vector<long> values) {
  return guarded_ranges<0>(values);
}

struct Owner {
  std::vector<long> values;
};

long member_ranges_guard_ok(Owner& owner) {
  if (owner.values.size() == 0) return 0;
  std::ranges::sort(owner.values);
  return summarize(owner.values).maximum;
}

bool guarded_nonempty_after_sort_ok(std::vector<long>& values) {
  if (values.size() == 0) return true;
  std::ranges::sort(values);
  if (values.empty()) {
    int* impossible = nullptr;
    return *impossible;
  }
  return true;
}

bool size_preserved_after_sort_ok(std::vector<long>& values) {
  auto before = values.size();
  std::ranges::sort(values);
  if (values.size() != before) {
    int* impossible = nullptr;
    return *impossible;
  }
  return true;
}

long empty_result_bad() {
  std::vector<long> values;
  return summarize(values).maximum;
}

long clear_between_guard_and_summary_bad(std::vector<long>& values) {
  if (values.size() == 0) return 0;
  values.clear();
  return summarize(values).maximum;
}

long null_after_ranges_bad(std::vector<long>& values) {
  std::ranges::sort(values);
  long* pointer = nullptr;
  return *pointer;
}

long comparator_null_bad() {
  std::vector<long> values{2, 1};
  std::ranges::sort(values, [](long left, long right) {
    long* pointer = nullptr;
    *pointer = 1;
    return left < right;
  });
  return values.front();
}

long comparator_initializes_ok() {
  std::vector<long> values{2, 1};
  long written;
  std::ranges::sort(values, [&written](long left, long right) {
    written = 7;
    return left < right;
  });
  return written;
}

// Known limitation of the existing custom-comparator path: the comparator's
// clear() effect does not reach this read. This model does not handle callbacks.
long FN_comparator_clears_other_bad() {
  std::vector<long> values{2, 1};
  std::vector<long> other{3};
  std::ranges::sort(values, [&other](long left, long right) {
    other.clear();
    return left < right;
  });
  return summarize(other).maximum;
}

struct Item {
  long key;
  long payload;
  explicit Item(long value) : key(value) {}
};

// Known limitation of the existing projection/nontrivial-element path.
long FN_projected_uninitialized_payload_bad() {
  std::vector<Item> values;
  values.emplace_back(2);
  values.emplace_back(1);
  std::ranges::sort(values, {}, &Item::key);
  return values.front().payload;
}

// The scalar permutation model forgets order and exact per-slot values.
long FP_sorted_value_pin_ok() {
  std::vector<long> values{2, 1};
  std::ranges::sort(values);
  if (values.front() != 1) {
    long* impossible = nullptr;
    return *impossible;
  }
  return values.front();
}

long empty_sort_ok() {
  std::vector<long> values;
  std::ranges::sort(values);
  return values.size();
}

long explicit_defaults_ok(std::vector<long>& values) {
  if (values.empty()) return 0;
  std::ranges::sort(values, std::ranges::less{}, std::identity{});
  return summarize(values).maximum;
}

bool capacity_preserved_ok(std::vector<long>& values) {
  auto before = values.capacity();
  std::ranges::sort(values);
  if (values.capacity() != before) {
    long* impossible = nullptr;
    return *impossible;
  }
  return true;
}

bool backing_storage_preserved_ok(std::vector<long>& values) {
  auto before = values.data();
  std::ranges::sort(values);
  if (values.data() != before) {
    long* impossible = nullptr;
    return *impossible;
  }
  return true;
}

long iterator_valid_after_sort_ok() {
  std::vector<long> values{2, 1};
  auto first = values.begin();
  std::ranges::sort(values);
  return *first;
}

long reference_valid_after_sort_ok() {
  std::vector<long> values{2, 1};
  auto& first = values.front();
  std::ranges::sort(values);
  return first;
}

bool return_iterator_is_end_ok(std::vector<long>& values) {
  auto result = std::ranges::sort(values);
  if (result != values.end()) {
    long* impossible = nullptr;
    return *impossible;
  }
  return true;
}

// A no-op that keeps the old first slot (2) would miss this real null access.
long sort_reaches_new_value_bad() {
  std::vector<long> values{2, 1};
  std::ranges::sort(values);
  if (values.front() == 1) {
    long* pointer = nullptr;
    return *pointer;
  }
  return values.front();
}

long uninitialized_insert_bad() {
  std::vector<long> values;
  long value;
  values.push_back(value);
  std::ranges::sort(values);
  return values.front();
}

long uninitialized_element_write_bad() {
  std::vector<long> values{2, 1};
  long value;
  values[1] = value;
  std::ranges::sort(values);
  return values.front();
}

long pointer_element_null_bad() {
  std::vector<long*> values{nullptr};
  std::ranges::sort(values);
  return *values.front();
}
} // namespace vector_sort_stats
