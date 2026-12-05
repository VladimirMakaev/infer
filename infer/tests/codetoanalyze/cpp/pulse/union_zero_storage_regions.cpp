/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>
#include <cstring>
#include <new>
#include <utility>

// A write at an offset from the address of an object writes the storage of any union inside it,
// however the offset is computed and wherever the write happens; an alias to a member of a union
// sees what a later copy or assignment stores there.
namespace union_zero_storage_regions {

union Part {
  unsigned word = 0;
  unsigned alt;
};

union Outer {
  Part part;
  unsigned alt;
  Outer() : part() {}
};

int nested_whole_zero_ok() {
  Outer a;
  Part copy = a.part;
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int nested_outer_byte_bad() {
  Outer a;
  reinterpret_cast<unsigned char*>(&a)[1] = 1;
  Part copy = a.part;
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int nested_outer_memset_bad() {
  Outer a;
  std::memset(reinterpret_cast<unsigned char*>(&a) + 1, 1, 1);
  Part copy = a.part;
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int nested_outer_memcpy_bad() {
  Outer a;
  unsigned char one = 1;
  std::memcpy(reinterpret_cast<unsigned char*>(&a) + 1, &one, 1);
  Part copy = a.part;
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

static void set_second_byte(unsigned char* p) { p[1] = 1; }

int nested_outer_callee_bad() {
  Outer a;
  set_second_byte(reinterpret_cast<unsigned char*>(&a));
  Part copy = a.part;
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void mutate(unsigned char* p);

int nested_outer_offset_unknown_bad() {
  Outer a;
  mutate(reinterpret_cast<unsigned char*>(&a) + 1);
  Part copy = a.part;
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Box {
  unsigned marker;
  Part value;
  Box() : marker(0), value() {}
};

static void write_at_box_offset(Box* box) {
  reinterpret_cast<unsigned char*>(box)[offsetof(Box, value) + 1] = 1;
}

int enclosing_struct_write_bad() {
  Box box;
  write_at_box_offset(&box);
  Part copy(box.value);
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int enclosing_struct_write_direct_bad() {
  Box box;
  reinterpret_cast<unsigned char*>(&box)[offsetof(Box, value) + 1] = 1;
  Part copy(box.value);
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int enclosing_struct_memset_offset_bad() {
  Box box;
  auto* raw = reinterpret_cast<unsigned char*>(&box);
  std::memset(raw + offsetof(Box, value) + 1, 1, 1);
  Part copy(box.value);
  if (copy.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// however many steps computed the address
union Wide {
  unsigned __int128 word = 0;
  unsigned char bytes[sizeof(word)];
};

static void write_tenth_byte(unsigned char* p) {
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  *p = 1;
}

int long_offset_chain_callee_bad() {
  Wide a;
  write_tenth_byte(reinterpret_cast<unsigned char*>(&a.word));
  auto b = a;
  if (b.word != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int long_offset_chain_bad() {
  Wide a;
  auto* p = reinterpret_cast<unsigned char*>(&a.word);
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  ++p;
  *p = 1;
  auto b = a;
  if (b.word != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a byte read through an offset is forgotten when the union is written, by a call too
void overwrite_part(Part* w);

int projected_byte_after_unknown_write_bad() {
  Part w;
  auto* p = reinterpret_cast<unsigned char*>(&w.word) + 1;
  unsigned before = *p;
  (void)before;
  overwrite_part(&w);
  if (*p != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

void overwrite_box(Box* b);

int projected_byte_after_unknown_struct_write_bad() {
  Box b;
  auto* p = reinterpret_cast<unsigned char*>(&b.value.word) + 1;
  unsigned before = *p;
  (void)before;
  overwrite_box(&b);
  if (*p != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int projected_byte_after_memset_bad() {
  Part w;
  auto* p = reinterpret_cast<unsigned char*>(&w.word) + 1;
  unsigned before = *p;
  std::memset(&w, 1, sizeof w);
  if (before == 0 && *p != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int projected_byte_after_placement_bad() {
  Part w;
  auto* p = reinterpret_cast<unsigned char*>(&w.word) + 1;
  unsigned before = *p;
  using T = unsigned;
  new (&w.word) T(256);
  if (before == 0 && *p != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// an alias to a member sees what an assignment stores in it
union Pointer {
  int* p = nullptr;
  std::uintptr_t raw;
};

int active_alias_move_bad() {
  int x = 9;
  Pointer a, b;
  a.p = &x;
  int** alias = &b.p;
  b = std::move(a);
  if (*alias == &x) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int alias_to_assigned_member_ok() {
  int value = 0;
  Pointer src, dst;
  src.p = &value;
  dst.p = nullptr;
  int** saved = &dst.p;
  dst = std::move(src);
  return **saved;
}

} // namespace union_zero_storage_regions
