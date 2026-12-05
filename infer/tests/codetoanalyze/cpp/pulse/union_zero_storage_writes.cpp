/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <new>

// Every way of writing part of a zero union storage makes the rest of it unknown again, and only
// writes do: reading, passing or capturing the address of a member keeps what the program stored.
namespace union_zero_storage_writes {

union Bytes {
  unsigned initial = 0;
  unsigned other;
};

int char_copy_bad() {
  Bytes u;
  reinterpret_cast<unsigned char*>(&u)[0] = 1;
  Bytes v = u;
  if (v.initial != 0) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int memcpy_copy_bad() {
  Bytes u;
  const unsigned one = 1;
  std::memcpy(&u, &one, sizeof(one));
  Bytes v = u;
  if (v.initial != 0) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int memset_assign_bad() {
  Bytes u, v;
  std::memset(&u, 1, sizeof(u));
  v = u;
  if (v.initial != 0) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int char_member_copy_bad() {
  Bytes u;
  reinterpret_cast<unsigned char*>(&u.initial)[0] = 1;
  Bytes v = u;
  if (v.initial != 0) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

struct Box {
  Bytes items[2];
};

int array_struct_copy_bad() {
  Box box;
  std::memset(&box.items[1], 1, sizeof(Bytes));
  Bytes v(box.items[1]);
  if (v.initial != 0) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

template <typename T>
union TemplateBytes {
  T initial = 0;
  T alternate;
};

int template_byte_copy_bad() {
  TemplateBytes<unsigned> u;
  reinterpret_cast<unsigned char*>(&u)[0] = 1;
  auto v = u;
  if (v.initial != 0) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

union Ptr {
  int* active = nullptr;
  std::uintptr_t inactive;
};

static void observe(const std::uintptr_t*) {}

int read_only_address_ok() {
  Ptr u;
  observe(&u.inactive);
  if (u.active != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int read_only_address_bad() {
  Ptr u;
  observe(&u.inactive);
  return *u.active;
}

static void observe_ref(const std::uintptr_t&) {}

int read_only_ref_ok() {
  Ptr u;
  observe_ref(u.inactive);
  if (u.active != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int read_only_ref_bad() {
  Ptr u;
  observe_ref(u.inactive);
  return *u.active;
}

int read_only_lambda_ok() {
  Ptr u;
  const std::uintptr_t& r = u.inactive;
  const auto peek = [&r]() { (void)&r; };
  peek();
  if (u.active != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int read_only_lambda_bad() {
  Ptr u;
  const std::uintptr_t& r = u.inactive;
  const auto peek = [&r]() { (void)&r; };
  peek();
  return *u.active;
}

int placement_member_copy_bad() {
  Ptr u;
  int local = 0;
  using Pointer = int*;
  new (&u.active) Pointer(&local);
  Ptr v(u);
  if (v.active != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int placement_whole_copy_bad() {
  Ptr u;
  int local = 0;
  using Pointer = int*;
  new (static_cast<void*>(&u)) Pointer(&local);
  Ptr v(u);
  if (v.active != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

// what a member points to is not part of the storage
struct Record {
  int* pointer = nullptr;
};

union Alias {
  Record* active = nullptr;
  std::uintptr_t inactive;
};

int unrelated_pointee_bad() {
  Record record;
  Alias u;
  u.active = &record;
  observe(&u.inactive);
  return *record.pointer;
}

void heap_allocation_bad() {
  union Allocation {
    void* active = nullptr;
    std::uintptr_t inactive;
  } u;
  u.active = std::malloc(16);
  observe(&u.inactive);
}

int unrelated_pointee_ok() {
  int value = 7;
  Record record;
  record.pointer = &value;
  Alias u;
  u.active = &record;
  observe(&u.inactive);
  return *record.pointer;
}

// A copy reads the storage, never a member, so a caller that destroyed a member keeps its path. An
// assignment starts the lifetime of the member it copies.
struct Small {
  char value;
  Small(char n) : value(n) {}
  ~Small() {}
};

union Lifetime {
  Small member;
  unsigned tag;
  Lifetime() : tag(0) {}
  ~Lifetime() {}
};

static unsigned copy_tag(const Lifetime& src) {
  Lifetime dst(src);
  return dst.tag;
}

int helper_live_copy_bad() {
  Lifetime src;
  src.tag = 7;
  if (copy_tag(src) == 7) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int helper_destroyed_copy_bad() {
  Lifetime src;
  new (&src.member) Small(1);
  src.member.~Small();
  src.tag = 7;
  if (copy_tag(src) == 7) {
    int* p = nullptr;
    *p = 1;
  }
  return 0;
}

int helper_destroyed_then_unconditional_bad() {
  Lifetime src;
  new (&src.member) Small(1);
  src.member.~Small();
  src.tag = 7;
  (void)copy_tag(src);
  int* p = nullptr;
  *p = 1;
  return 0;
}

int reactivate_by_assignment_ok() {
  Lifetime src, dst;
  new (&src.member) Small(7);
  new (&dst.member) Small(3);
  dst.member.~Small();
  dst.tag = 9;
  dst = src;
  const int got = dst.member.value;
  dst.member.~Small();
  src.member.~Small();
  return got != 7;
}

} // namespace union_zero_storage_writes
