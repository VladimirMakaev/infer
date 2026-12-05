/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <new>

// The members of a union share its storage. When the initializer of a union stores zero into a
// member that no other member is larger than, every byte of the storage is zero, so the other
// members read zero too until part of the storage is written; copies of the union carry that.
namespace union_zero_storage {

// 8 bytes, like the uint64_t member it is punned with
struct Bits {
  std::uint32_t size : 31;
  std::uint32_t external : 1;
  std::uint32_t no_heap : 1;
  std::uint32_t capacity : 31;
};

struct Zeroed {
  int* p = nullptr;
  union Info {
    Bits bits;
    std::uint64_t value = 0;
  } info;
};

void bitfield_of_other_member_ok() {
  Zeroed z;
  if (z.info.bits.capacity > 0) {
    *z.p = 1;
  }
}

void bitfield_of_other_member_bad() {
  Zeroed z;
  if (z.info.bits.capacity == 0) {
    *z.p = 1;
  }
}

void initialized_member_ok() {
  Zeroed z;
  if (z.info.value > 0) {
    *z.p = 1;
  }
}

// The same zero written by a constructor's member initializer list.
struct ZeroedByConstructor {
  int* p = nullptr;
  union Info {
    Bits bits;
    std::uint64_t value;
    Info() : value(0) {}
  } info;
};

void member_initializer_list_ok() {
  ZeroedByConstructor z;
  if (z.info.bits.size != 0) {
    *z.p = 1;
  }
}

template <class T>
void swap_values(T& a, T& b) {
  T tmp(static_cast<T&&>(a));
  a = static_cast<T&&>(b);
  b = static_cast<T&&>(tmp);
}

// A growable buffer whose size and capacity are bit-fields over a zeroed word: a fresh buffer has
// capacity 0, so appending allocates before writing through the null data pointer.
struct Buffer {
  int* data = nullptr;
  union Info {
    Bits bits;
    std::uint64_t value = 0;
  } info;

  Buffer() = default;

  // leaves [other] with the empty state of a fresh buffer
  Buffer(Buffer&& other) {
    swap_values(data, other.data);
    swap_values(info, other.info);
  }

  ~Buffer() {
    for (std::uint32_t i = 0; i < info.bits.size; i++) {
      data[i] = 0;
    }
    delete[] data;
  }

  void grow() {
    std::uint32_t capacity = info.bits.capacity * 2 + 1;
    int* fresh = new int[capacity];
    for (std::uint32_t i = 0; i < info.bits.size; i++) {
      fresh[i] = data[i];
    }
    delete[] data;
    data = fresh;
    info.bits.capacity = capacity;
  }

  void append(int x) {
    if (info.bits.size == info.bits.capacity) {
      grow();
    }
    data[info.bits.size] = x;
    info.bits.size++;
  }

  void append_without_growing(int x) {
    data[info.bits.size] = x;
    info.bits.size++;
  }
};

void append_to_fresh_buffer_ok() {
  Buffer b;
  b.append(1);
}

void append_without_growing_to_fresh_buffer_bad() {
  Buffer b;
  b.append_without_growing(1);
}

// The moved-from buffer gets the fresh buffer's null data and zero size through copies of the
// union, so its destructor writes nothing.
void destroy_moved_from_buffer_ok() {
  Buffer a;
  a.append(1);
  Buffer b(static_cast<Buffer&&>(a));
}

// The implicit copy and move operations of a union copy its storage.
void copy_of_zeroed_union_ok() {
  Zeroed z;
  Zeroed::Info copy(z.info);
  if (copy.bits.capacity > 0) {
    *z.p = 1;
  }
}

void assignment_of_zeroed_union_ok() {
  Zeroed z;
  Zeroed other;
  other.info.bits.size = 3;
  other.info = z.info;
  if (other.info.bits.size > 0) {
    *z.p = 1;
  }
}

void copy_of_union_zeroed_by_constructor_ok() {
  ZeroedByConstructor z;
  ZeroedByConstructor::Info copy(z.info);
  if (copy.bits.size != 0) {
    *z.p = 1;
  }
}

// FP: the storage of a union that does not set its own initial value is not modelled, so neither is
// the zero stored here, nor its copy.
union Unset {
  Bits bits;
  std::uint64_t value;
};

void FP_copy_of_union_without_initializer_ok() {
  Zeroed z;
  Unset u;
  u.value = 0;
  Unset copy(u);
  if (copy.value != 0) {
    *z.p = 1;
  }
}

void assignment_of_non_zero_union_bad() {
  Zeroed z;
  Zeroed other;
  z.info.bits.size = 3;
  other.info = z.info;
  if (other.info.bits.size == 3) {
    *z.p = 1;
  }
}

// The same union as a member of a class template.
template <class T>
struct TemplateHolder {
  T* p = nullptr;
  union Info {
    Bits bits;
    std::uint64_t value = 0;
  } info;
};

void union_in_class_template_ok() {
  TemplateHolder<int> h;
  if (h.info.bits.capacity > 0) {
    *h.p = 1;
  }
}

// A non-zero initializer says nothing about the bits of the other member.
struct NonZero {
  int* p = nullptr;
  union Info {
    Bits bits;
    std::uint64_t value = 1;
  } info;
};

void non_zero_initializer_bad() {
  NonZero z;
  if (z.info.bits.size != 0) {
    *z.p = 1;
  }
}

// [parts] is larger than the zeroed member: its second half was never written.
struct PartialOverlap {
  int* p = nullptr;
  union Info {
    struct Parts {
      std::uint32_t lo;
      std::uint32_t hi;
    } parts;
    std::uint32_t low = 0;
  } info;
};

void partial_overlap_high_half_bad() {
  PartialOverlap z;
  if (z.info.parts.hi != 0) {
    *z.p = 1;
  }
}

// FP: [lo] lies in the zeroed bytes, but a zero member smaller than the storage zeroes nothing else.
void FP_partial_overlap_low_half_ok() {
  PartialOverlap z;
  if (z.info.parts.lo != 0) {
    *z.p = 1;
  }
}

// Nested structs, arrays and unions in zero storage are zero too.
struct Nested {
  int* p = nullptr;
  union Word {
    struct Halves {
      struct Low {
        std::uint8_t bytes[2];
      } low;
      std::uint16_t high;
    } halves;
    std::uint32_t raw = 0;
  } word;
};

void nested_struct_ok() {
  Nested n;
  if (n.word.halves.low.bytes[1] != 0 || n.word.halves.high != 0) {
    *n.p = 1;
  }
}

struct NestedUnion {
  int* p = nullptr;
  union Word {
    struct Halves {
      union Low {
        std::uint16_t half;
        std::uint8_t bytes[2];
      } low;
      std::uint16_t high;
    } halves;
    std::uint32_t raw = 0;
  } word;
};

void nested_union_ok() {
  NestedUnion n;
  if (n.word.halves.low.half != 0) {
    *n.p = 1;
  }
}

// A write to part of the storage makes the rest unknown again. Here the members share a common
// initial sequence, so reading the other one is valid and gives 1.
struct First {
  unsigned count;
};

struct Second {
  unsigned count;
};

union Count {
  unsigned zero = 0;
  First first;
  Second second;
};

void common_initial_sequence_bad() {
  Count u;
  u.first.count = 1;
  int* p = nullptr;
  if (u.second.count != 0) {
    *p = 1;
  }
}

void copy_of_common_initial_sequence_bad() {
  Count u;
  u.first.count = 1;
  Count v = u;
  int* p = nullptr;
  if (v.second.count != 0) {
    *p = 1;
  }
}

void assignment_of_common_initial_sequence_bad() {
  Count u;
  Count v;
  u.first.count = 1;
  v = u;
  int* p = nullptr;
  if (v.second.count != 0) {
    *p = 1;
  }
}

// The same through a pointer to the member and in a callee.
void write_through_member_pointer_bad() {
  Count u;
  First* first = &u.first;
  first->count = 1;
  int* p = nullptr;
  if (u.second.count != 0) {
    *p = 1;
  }
}

void set_first(Count* count) { count->first.count = 1; }

void write_in_callee_bad() {
  Count u;
  set_first(&u);
  int* p = nullptr;
  if (u.second.count != 0) {
    *p = 1;
  }
}

// A null pointer to data member is not all-zero bytes (it is all ones on the Itanium ABI), so the
// storage of this union is not modelled and the other member is unknown.
struct Holder {
  int field;
};

union MemberPointer {
  int Holder::*member = nullptr;
  std::uintptr_t raw;
};

void member_pointer_representation_bad() {
  MemberPointer m;
  int* p = nullptr;
  if (m.raw != 0) {
    *p = 1;
  }
}

// A copy reads the storage, not the members, so a member whose lifetime ended is not accessed. What
// the program stored there is not carried: the copy of [tag] is unknown, and may be 7.
struct Small {
  char value;
  Small(char n) : value(n) {}
  ~Small() {}
};

union WithDestroyedMember {
  Small inactive;
  unsigned tag;
  WithDestroyedMember() : tag(0) {}
  ~WithDestroyedMember() {}
};

unsigned copy_with_destroyed_member_ok() {
  WithDestroyedMember u;
  new (&u.inactive) Small(1);
  u.inactive.~Small();
  u.tag = 7;
  WithDestroyedMember v(u);
  return v.tag;
}

unsigned assignment_with_destroyed_member_ok() {
  WithDestroyedMember u;
  WithDestroyedMember v;
  new (&u.inactive) Small(1);
  u.inactive.~Small();
  u.tag = 7;
  v = u;
  return v.tag;
}

void copy_carries_active_member_bad() {
  WithDestroyedMember u;
  new (&u.inactive) Small(1);
  u.inactive.~Small();
  u.tag = 7;
  WithDestroyedMember v(u);
  int* p = nullptr;
  if (v.tag == 7) {
    *p = 1;
  }
}

unsigned copy_after_trivial_destructor_ok() {
  Count u;
  u.first.count = 3;
  u.first.~First();
  u.second.count = 4;
  Count v(u);
  return v.second.count;
}

// FN: a pointer member of zero storage is null, but the zero read there does not say so.
struct TaggedPointer {
  union Storage {
    int* ptr;
    std::uintptr_t raw = 0;
  } storage;
};

int FN_pointer_member_of_zeroed_union_bad() {
  TaggedPointer t;
  return *t.storage.ptr;
}

int FN_pointer_member_of_copied_union_bad() {
  TaggedPointer t;
  TaggedPointer::Storage copy(t.storage);
  return *copy.ptr;
}

// FP: the initializer of a member of an anonymous union is stored at a path that reads of that
// member do not use, even when they read the initialized member itself.
struct Anonymous {
  int* p = nullptr;
  union {
    Bits bits;
    std::uint64_t value = 0;
  };
};

void FP_anonymous_union_ok() {
  Anonymous a;
  if (a.bits.capacity > 0) {
    *a.p = 1;
  }
}

// A vector whose size and capacity are bit-fields of such a union: a fresh vector has capacity 0,
// so filling it allocates first, and moving out of a vector leaves it with a fresh vector's empty
// storage through the copies of the union that swap it.
struct Vec {
  union Info {
    Bits bits;
    std::uint64_t value = 0;
  };

  int* data = nullptr;
  Info info;

  Vec() = default;
  Vec(const Vec& other) { assign(other.data, other.size()); }
  Vec(Vec&& other) { *this = static_cast<Vec&&>(other); }
  ~Vec() { reset(); }

  std::uint32_t size() const { return info.bits.size; }
  std::uint32_t capacity() const { return info.bits.capacity; }
  bool external() const { return info.bits.external; }

  void reset() {
    for (std::uint32_t i = 0; i < size(); i++) {
      data[i] = 0;
    }
    if (!external()) {
      delete[] data;
    }
    data = nullptr;
    info = {};
  }

  void reset(std::uint32_t n) {
    reset();
    data = new int[n];
    info.bits.capacity = n;
    info.bits.external = false;
  }

  void assign(const int* src, std::uint32_t n) {
    if (n > capacity()) {
      reset(n);
    }
    for (std::uint32_t i = 0; i < n; i++) {
      data[i] = src[i];
    }
    info.bits.size = n;
  }

  Vec& operator=(Vec&& rhs) {
    if (!external() && !rhs.external()) {
      swap_values(data, rhs.data);
      swap_values(info, rhs.info);
    } else {
      assign(rhs.data, rhs.size());
    }
    return *this;
  }
};

void copy_into_fresh_vector_ok(const Vec& a) { Vec b(a); }

void move_from_filled_vector_ok() {
  int values[2] = {1, 2};
  Vec a;
  a.assign(values, 2);
  Vec b(static_cast<Vec&&>(a));
}

void reserve_fresh_vector_ok(std::uint32_t n) {
  Vec v;
  if (n > v.capacity()) {
    v.reset(n);
  }
  if (n > 0) {
    v.data[0] = 1;
  }
}

// a write to another member makes the capacity unknown: it may be large while the data is null
void fill_after_write_to_other_member_bad() {
  int values[1] = {1};
  Vec v;
  v.info.value = ~0ull;
  v.assign(values, 1);
}

void write_info(Vec::Info* info);

// so does a call the analysis does not see
void fill_after_unknown_call_bad() {
  int values[1] = {1};
  Vec v;
  write_info(&v.info);
  v.assign(values, 1);
}

// and a copy of storage it knows nothing of
void fill_after_copy_of_unknown_union_bad(const Vec::Info& unknown) {
  int values[1] = {1};
  Vec v;
  v.info = unknown;
  v.assign(values, 1);
}

int fresh_vector_data_is_null_bad() {
  Vec v;
  return v.data[0];
}

} // namespace union_zero_storage
