/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstring>
#include <new>
#include <utility>

// A write at an offset from a pointer into zero union storage writes that storage too, whether the
// pointer was taken to a member or to the union, and in the procedure, in a callee or in a library
// call. A copy or an assignment makes new members, and starts the lifetime of none of the old ones.
namespace union_zero_storage_offsets {

union Word {
  std::uint32_t raw;
  unsigned char bytes[4];
  Word() : raw(0) {}
};

int offset_pointer_bad() {
  Word src;
  Word w(src);
  auto* b = reinterpret_cast<unsigned char*>(&w.raw);
  *(b + 1) = 1;
  if (w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int offset_union_pointer_bad() {
  Word src;
  Word w(src);
  auto* b = reinterpret_cast<unsigned char*>(&w);
  *(b + 1) = 1;
  if (w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int indexed_pointer_bad() {
  Word src;
  Word w(src);
  auto* b = reinterpret_cast<unsigned char*>(&w.raw);
  b[1] = 1;
  if (w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

static void write_byte(unsigned char* b, unsigned offset) { *(b + offset) = 1; }

int offset_write_in_callee_bad() {
  Word src;
  Word w(src);
  write_byte(reinterpret_cast<unsigned char*>(&w.raw), 1);
  if (w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Wrapper {
  Word w;
};

int memcpy_parent_bad() {
  Word zero;
  Wrapper src{zero}, dst{zero};
  src.w.raw = 65536;
  std::memcpy(&dst, &src, sizeof(dst));
  if (dst.w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int memcpy_into_offset_bad() {
  Word src;
  Word w(src);
  const unsigned char one = 1;
  auto* b = reinterpret_cast<unsigned char*>(&w.raw);
  std::memcpy(b + 1, &one, 1);
  if (w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int memset_into_offset_bad() {
  Word src;
  Word w(src);
  auto* b = reinterpret_cast<unsigned char*>(&w.raw);
  std::memset(b + 1, 1, 1);
  if (w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

union Nested {
  Word w;
  std::uint32_t raw;
  Nested() : raw(0) {}
};

int nested_active_member_byte_bad() {
  Nested src;
  new (&src.w) Word();
  Nested dst(src);
  auto* b = reinterpret_cast<unsigned char*>(&dst.w.raw);
  *(b + 1) = 1;
  if (dst.w.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_active_member_offset_bad() {
  Word src;
  Word dst(std::move(src));
  auto* b = reinterpret_cast<unsigned char*>(&dst.raw);
  *(b + 1) = 1;
  if (dst.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int assignment_active_member_offset_bad() {
  Word src, dst;
  dst = src;
  auto* b = reinterpret_cast<unsigned char*>(&dst.raw);
  *(b + 1) = 1;
  if (dst.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int chained_assignment_bad() {
  Word src, dst;
  Word& result = (dst = src);
  result.raw = 1;
  if (dst.raw != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the copy of a null pointer member is null
union Ptr {
  int* p;
  std::uintptr_t raw;
  Ptr() : p(nullptr) {}
};

int copy_active_null_else_ok() {
  Ptr src;
  Ptr dst(src);
  if (dst.p != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// FN: the zero read through the copied pointer member is not known to be a null pointer
int FN_copy_active_null_bad() {
  Ptr src;
  Ptr dst(src);
  return *dst.p;
}

// The assignment makes [tag] the active member of [dst]: the member destroyed before stays dead
// for the pointer saved to it.
struct Small {
  int v;
  Small(int i) : v(i) {}
  ~Small() {}
};

union Lifetime {
  Small member;
  unsigned tag;
  Lifetime() : tag(0) {}
  ~Lifetime() {}
};

int dest_inactive_after_assign_bad() {
  Lifetime src, dst;
  new (&dst.member) Small(7);
  Small* dead = &dst.member;
  dst.member.~Small();
  dst.tag = 12;
  dst = src;
  return dead->v;
}

// FN: [member] is not the active member of [dst] after the assignment either, but a new access
// reaches a new member
int FN_inactive_source_alias_bad() {
  Lifetime src, dst;
  new (&dst.member) Small(7);
  dst.member.~Small();
  dst.tag = 12;
  dst = src;
  return dst.member.v;
}

// a projection in one union does not touch an explicit null in another
union PairOrRaw {
  struct Pair {
    int* p;
    unsigned flag;
  } pair;
  unsigned __int128 raw;
  PairOrRaw() : raw(0) {}
};

int projection_in_separate_union_ok() {
  PairOrRaw a;
  a.pair.p = nullptr;
  Word zero;
  Word w(zero);
  if (w.raw != 0) {
    return 0;
  }
  a.pair.flag = 1;
  if (a.pair.p != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int no_projection_control_ok() {
  PairOrRaw a;
  a.pair.p = nullptr;
  a.pair.flag = 1;
  if (a.pair.p != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace union_zero_storage_offsets
