/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <initializer_list>

// __builtin_bit_cast between std::initializer_list and a class with the same
// layout: the cast reads its operand, and only a cast between two lists copies
// a list

namespace builtin_bit_cast_initializer_list {

using IntList = std::initializer_list<int>;

struct RawList {
  const int* data;
  decltype(sizeof(0)) size;
};

static_assert(sizeof(RawList) == sizeof(IntList), "same layout size");

void list_source_null_bad() {
  const IntList* p = nullptr;
  RawList result = __builtin_bit_cast(RawList, *p);
  (void)sizeof(result);
}

void list_source_deleted_bad() {
  const IntList* p = new IntList{};
  delete p;
  RawList result = __builtin_bit_cast(RawList, *p);
  (void)sizeof(result);
}

void list_source_valid_ok() {
  const IntList* p = new IntList{};
  RawList result = __builtin_bit_cast(RawList, *p);
  (void)sizeof(result);
  delete p;
}

decltype(sizeof(0)) list_size_through_null_bad() {
  const IntList* p = nullptr;
  return p->size();
}

// the reverse cast: the operand is not a list
void raw_source_null_bad() {
  const RawList* p = nullptr;
  IntList list = __builtin_bit_cast(IntList, *p);
  (void)sizeof(list);
}

decltype(sizeof(0)) raw_source_valid_ok() {
  RawList raw{nullptr, 0};
  IntList list = __builtin_bit_cast(IntList, raw);
  return list.size();
}

// a union target reads its operand too
union RawUnion {
  unsigned char bytes[sizeof(IntList)];
};

void union_from_list_null_bad() {
  const IntList* src = nullptr;
  RawUnion result = __builtin_bit_cast(RawUnion, *src);
  (void)sizeof(result);
}

void union_from_list_deleted_bad() {
  const IntList* src = new IntList{};
  delete src;
  RawUnion result = __builtin_bit_cast(RawUnion, *src);
  (void)sizeof(result);
}

void union_from_list_valid_ok() {
  const IntList* src = new IntList{};
  RawUnion result = __builtin_bit_cast(RawUnion, *src);
  (void)sizeof(result);
  delete src;
}

// lists of different element types share their layout: the result keeps the
// operand's elements and size
using UnsignedList = std::initializer_list<unsigned>;

unsigned empty_list_rebind_bad() {
  IntList src{};
  UnsignedList result = __builtin_bit_cast(UnsignedList, src);
  return *result.begin();
}

unsigned nonempty_list_rebind_ok() {
  IntList src{1, 2};
  UnsignedList result = __builtin_bit_cast(UnsignedList, src);
  return *result.begin();
}

} // namespace builtin_bit_cast_initializer_list
