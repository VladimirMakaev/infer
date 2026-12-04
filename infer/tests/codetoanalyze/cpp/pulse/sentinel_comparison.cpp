/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cfloat>
#include <climits>
#include <limits>
#include <vector>

namespace sentinel_comparison {

struct Item {
  int id;
  float weight;
  double precise_weight;
  int rank;
  unsigned count;
  long total;
  unsigned char level;
};

// A search seeded with the end of the range of the type assigns on its first
// iteration unless the element equals the seed. These searches assume that no
// element does: weights are finite, not NaN and below FLT_MAX, ranks are not
// INT_MAX, and so on. A caller passing such an element still gets the report.

int lightest_float_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lightest = nullptr;
  float best = FLT_MAX;
  for (const auto& item : items) {
    if (item.weight < best) {
      best = item.weight;
      lightest = &item;
    }
  }
  return lightest->id;
}

int lowest_rank_int_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lowest = nullptr;
  int best = INT_MAX;
  for (const auto& item : items) {
    if (best > item.rank) {
      best = item.rank;
      lowest = &item;
    }
  }
  return lowest->id;
}

int fewest_uint_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* fewest = nullptr;
  unsigned best = UINT_MAX;
  for (const auto& item : items) {
    if (item.count < best) {
      best = item.count;
      fewest = &item;
    }
  }
  return fewest->id;
}

int heaviest_minus_float_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* heaviest = nullptr;
  float best = -FLT_MAX;
  for (const auto& item : items) {
    if (item.weight > best) {
      best = item.weight;
      heaviest = &item;
    }
  }
  return heaviest->id;
}

int highest_rank_int_min_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* highest = nullptr;
  int best = INT_MIN;
  for (const auto& item : items) {
    if (item.rank > best) {
      best = item.rank;
      highest = &item;
    }
  }
  return highest->id;
}

int lightest_precise_double_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lightest = nullptr;
  double best = DBL_MAX;
  for (const auto& item : items) {
    if (item.precise_weight < best) {
      best = item.precise_weight;
      lightest = &item;
    }
  }
  return lightest->id;
}

int lightest_of_count_ok(const Item* items, int n) {
  if (n <= 0) {
    return -1;
  }
  const Item* lightest = nullptr;
  float best = FLT_MAX;
  for (int i = 0; i < n; i++) {
    if (items[i].weight < best) {
      best = items[i].weight;
      lightest = &items[i];
    }
  }
  return lightest->id;
}

int lightest_of_two_ok(const Item* items) {
  const Item* lightest = nullptr;
  float best = FLT_MAX;
  for (int i = 0; i < 2; i++) {
    if (items[i].weight < best) {
      best = items[i].weight;
      lightest = &items[i];
    }
  }
  return lightest->id;
}

// the library function has no body to analyse, so its result is not known to
// be the seed
int FP_lightest_limits_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lightest = nullptr;
  float best = std::numeric_limits<float>::max();
  for (const auto& item : items) {
    if (item.weight < best) {
      best = item.weight;
      lightest = &item;
    }
  }
  return lightest->id;
}

// the negation of DBL_MAX is too large to be computed exactly, so the value is
// not known to be the seed
int FP_heaviest_minus_double_max_ok(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* heaviest = nullptr;
  double best = -DBL_MAX;
  for (const auto& item : items) {
    if (item.precise_weight > best) {
      best = item.precise_weight;
      heaviest = &item;
    }
  }
  return heaviest->id;
}

// the loop may not run at all
int lightest_of_count_bad(const Item* items, int n) {
  const Item* lightest = nullptr;
  float best = FLT_MAX;
  for (int i = 0; i < n; i++) {
    if (items[i].weight < best) {
      best = items[i].weight;
      lightest = &items[i];
    }
  }
  return lightest->id;
}

int lightest_in(const std::vector<Item>& items) {
  const Item* lightest = nullptr;
  float best = FLT_MAX;
  for (const auto& item : items) {
    if (item.weight < best) {
      best = item.weight;
      lightest = &item;
    }
  }
  return lightest->id;
}

int lightest_in_empty_bad() {
  std::vector<Item> none;
  return lightest_in(none);
}

// any weight can be at least [limit]
int first_below_limit_bad(const std::vector<Item>& items, float limit) {
  if (items.empty()) {
    return -1;
  }
  const Item* found = nullptr;
  for (const auto& item : items) {
    if (item.weight < limit) {
      found = &item;
    }
  }
  return found->id;
}

// INT_MAX is not the largest long
int smallest_total_int_max_bad(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* smallest = nullptr;
  long best = INT_MAX;
  for (const auto& item : items) {
    if (item.total < best) {
      best = item.total;
      smallest = &item;
    }
  }
  return smallest->id;
}

// FLT_MAX is not the largest double: a finite weight of 1e40 is not below it
int lightest_double_float_max_bad(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lightest = nullptr;
  double best = FLT_MAX;
  for (const auto& item : items) {
    if (item.precise_weight < best) {
      best = item.precise_weight;
      lightest = &item;
    }
  }
  return lightest->id;
}

// the comparison is made in double, where the float seed is not the largest
int lightest_float_seed_double_weight_bad(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lightest = nullptr;
  float best = FLT_MAX;
  for (const auto& item : items) {
    if (item.precise_weight < best) {
      best = item.precise_weight;
      lightest = &item;
    }
  }
  return lightest->id;
}

// every count can be zero
int most_from_zero_bad(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* most = nullptr;
  unsigned best = 0;
  for (const auto& item : items) {
    if (item.count > best) {
      best = item.count;
      most = &item;
    }
  }
  return most->id;
}

// a byte can be 0xFF
int lowest_level_uchar_max_bad(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* lowest = nullptr;
  unsigned char best = UCHAR_MAX;
  for (const auto& item : items) {
    if (item.level < best) {
      best = item.level;
      lowest = &item;
    }
  }
  return lowest->id;
}

// FLT_MIN is the smallest positive float, not the lowest one
int heaviest_flt_min_bad(const std::vector<Item>& items) {
  if (items.empty()) {
    return -1;
  }
  const Item* heaviest = nullptr;
  float best = FLT_MIN;
  for (const auto& item : items) {
    if (item.weight > best) {
      best = item.weight;
      heaviest = &item;
    }
  }
  return heaviest->id;
}

// a bound that is never updated is not the seed of a search
int named_int_max_guard_bad(const Item& item) {
  const int limit = INT_MAX;
  const Item* p = &item;
  if (item.rank >= limit) {
    p = nullptr;
  }
  return p->id;
}

// Guards that test the end of a range, or a value that reaches it, mean that
// end to be possible.

int explicit_upper_guard_bad(int input) {
  if (input >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int explicit_lower_guard_bad(int input) {
  if (input <= INT_MIN) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int derived_int_max(int offset) {
  if (offset < 0) {
    return 0;
  }
  int value = INT_MAX - offset;
  if (value >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return value;
}

int derived_int_max_from_zero_bad() { return derived_int_max(0); }

int derived_xor_max_bad(unsigned input) {
  unsigned value = input ^ 1u;
  if (value >= UINT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int derived_plus_one_max_bad(int input) {
  int value = input + 1;
  if (value >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int derived_add_from_input_bad(const int* input) {
  int value = *input + 1;
  if (value >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int derived_array_input_max_bad(const int* input) {
  int value = *input;
  if (value >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a finite double of 1e40 is above FLT_MAX
int promoted_float_threshold_bad(double weight) {
  if (weight >= FLT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// this double is below FLT_MAX, which it rounds to as a float
int near_float_max_double_threshold_bad(double weight) {
  if (weight >= 3.4028234e38) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int finite_double_max_edge_bad(double weight) {
  if (weight >= DBL_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int narrow_max_control_bad(unsigned char level) {
  if (level >= UCHAR_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int wide_max_control_bad(long total) {
  if (total >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int wide_after_arithmetic_bad(int total) {
  long wider = static_cast<long>(total) + 1;
  if (wider >= INT_MAX) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int rank_is_int_max_bad(const Item& item) {
  const Item* p = &item;
  if (item.rank == INT_MAX) {
    p = nullptr;
  }
  return p->id;
}

int rank_is_not_int_max_bad(const Item& item) {
  const Item* p = nullptr;
  if (item.rank != INT_MAX) {
    p = &item;
  }
  return p->id;
}

int boundary_use_after_delete_bad(int input) {
  int* p = new int(42);
  if (input >= INT_MAX) {
    delete p;
    return *p;
  }
  delete p;
  return 0;
}

// only the null left by the search depends on its seed being beaten
int use_after_delete_when_seed_unbeaten_bad(const Item& item) {
  int* scratch = new int(0);
  float best = FLT_MAX;
  if (item.weight < best) {
    best = item.weight;
  } else {
    delete scratch;
    return *scratch;
  }
  delete scratch;
  return 0;
}

int lighter_than_float_max_id(const Item& item) {
  const Item* lighter = nullptr;
  float best = FLT_MAX;
  if (item.weight < best) {
    best = item.weight;
    lighter = &item;
  }
  return lighter->id;
}

int lighter_than_float_max_id_ok() {
  Item item = {1, 2.0f, 2.0, 3, 4u, 5};
  return lighter_than_float_max_id(item);
}

// the element is the seed
int lighter_than_float_max_id_bad() {
  Item item = {1, FLT_MAX, 2.0, 3, 4u, 5};
  return lighter_than_float_max_id(item);
}

// NaN is not less than anything
int lighter_than_float_max_id_nan_bad() {
  Item item = {1, std::numeric_limits<float>::quiet_NaN(), 2.0, 3, 4u, 5};
  return lighter_than_float_max_id(item);
}

int lower_than_int_max_id(const Item& item) {
  const Item* lower = nullptr;
  int best = INT_MAX;
  if (item.rank < best) {
    best = item.rank;
    lower = &item;
  }
  return lower->id;
}

int lower_than_int_max_id_bad() {
  Item item = {1, 2.0f, 2.0, INT_MAX, 4u, 5};
  return lower_than_int_max_id(item);
}

} // namespace sentinel_comparison
