/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The copy and move operations that the compiler defines for a union copy its
// object representation, whichever member is active: the copy takes the values
// of the member written last.

#include <new>

extern "C" int open(const char* path, int flags, ...);
extern "C" int close(int fd);

namespace union_overlap {

union Number {
  int value;
  float ratio;
};

int copy_constructed_ok() {
  Number from;
  from.value = 1;
  Number to = from;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_constructed_ok() {
  Number from;
  from.value = 1;
  Number to = static_cast<Number&&>(from);
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_assigned_ok() {
  Number from;
  from.value = 1;
  Number to;
  to.value = 0;
  to = from;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_assigned_ok() {
  Number from;
  from.value = 1;
  Number to;
  to.value = 0;
  to = static_cast<Number&&>(from);
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The copy replaces what the destination held.
int copy_assigned_zero_bad() {
  Number from;
  from.value = 0;
  Number to;
  to.value = 1;
  to = from;
  if (to.value == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Unions nested in a union or in a struct are copied with the enclosing object.
union Outer {
  Number inner;
  char tag;
};

int nested_union_copied_ok() {
  Outer from;
  from.inner.value = 1;
  Outer to = from;
  if (to.inner.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Holder {
  int tag;
  Number number;
};

int holder_copied_ok() {
  Holder from;
  from.tag = 0;
  from.number.value = 1;
  Holder to = from;
  if (to.number.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The copy of an anonymous union member of a class is not modelled yet.
struct Tagged {
  int kind;
  union {
    int value;
    float ratio;
  };
};

int FP_anonymous_union_copied_ok() {
  Tagged from;
  from.kind = 1;
  from.value = 1;
  Tagged to = from;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FP_anonymous_union_assigned_ok() {
  Tagged from;
  from.kind = 1;
  from.value = 1;
  Tagged to;
  to.kind = 1;
  to.value = 0;
  to = from;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

template <typename T>
union Slot {
  T value;
  float ratio;
};

int template_union_copied_ok() {
  Slot<int> from;
  from.value = 1;
  Slot<int> to = from;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A union with an array member keeps the translation of its copy, which copies
// nothing.
union WithArray {
  int values[2];
  float ratio;
};

int FP_array_member_copied_ok() {
  WithArray from;
  from.values[0] = 1;
  from.values[1] = 1;
  WithArray to = from;
  if (to.values[1] != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

union LongArray {
  int values[6];
  float ratio;
};

int long_array_assigned_zero_bad() {
  LongArray from;
  LongArray to;
  from.values[0] = 0;
  to.values[0] = 1;
  to = from;
  if (to.values[0] == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A store into a member of a struct member writes that struct only.
union Pair {
  struct {
    int a;
    int b;
  } s;
  long whole;
};

int struct_member_fields_kept_ok() {
  Pair p;
  p.s.a = 1;
  p.s.b = 2;
  if (p.s.a != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// A copy written by the user does what it says: here the constructor sets
// [value] to 1 and the assignment keeps the destination.
union UserCopied {
  int value;
  float ratio;
  UserCopied() : value(0) {}
  UserCopied(const UserCopied&) : value(1) {}
  UserCopied& operator=(const UserCopied&) { return *this; }
};

int user_written_copy_ok() {
  UserCopied from;
  UserCopied to = from;
  from.value = 2;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int user_written_assignment_ok() {
  UserCopied from;
  UserCopied to;
  to.value = 1;
  to = from;
  from.value = 2;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The value stored into a bit-field is truncated to its width, which Infer does
// not model: the copy of a bit-field is unknown.
struct Bits {
  unsigned code : 1;
};

union BitCell {
  Bits bits;
  float ratio;
};

int bitfield_copy_constructed_zero_bad() {
  BitCell a;
  unsigned two = 2;
  a.bits.code = two;
  BitCell b = a;
  int* p = nullptr;
  return b.bits.code == 0 ? *p : 0;
}

int bitfield_copy_assigned_zero_bad() {
  BitCell a;
  unsigned two = 2;
  a.bits.code = two;
  BitCell b;
  b.bits.code = 1;
  b = a;
  int* p = nullptr;
  return b.bits.code == 0 ? *p : 0;
}

union Nibbles {
  struct {
    unsigned lo : 4;
    unsigned hi : 4;
  } halves;
  unsigned char byte;
};

int FP_bitfield_member_copied_ok() {
  Nibbles from;
  from.halves.lo = 1;
  from.halves.hi = 2;
  Nibbles to = from;
  if (to.halves.lo != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Infer models each member as a field of its own: a store into one member leaves
// the old values of the others in their cells. A copy takes only the cells
// written after every write to the other members, and never memory owned through
// a member, which the source keeps.
union Cell {
  int* ptr;
  unsigned long bits;
};

Cell dormant_pointer_copy_constructed_leak_bad() {
  Cell from;
  from.ptr = new int(3);
  from.bits = 0;
  Cell to(from);
  return to;
}

Cell dormant_pointer_move_constructed_leak_bad() {
  Cell from;
  from.ptr = new int(3);
  from.bits = 0;
  Cell to(static_cast<Cell&&>(from));
  return to;
}

void dormant_pointer_copy_assigned_leak_bad(Cell& to) {
  Cell from;
  from.ptr = new int(3);
  from.bits = 0;
  to = from;
}

Cell ordinary_member_write_leak_bad() {
  Cell src;
  src.bits = 0;
  Cell dst;
  dst.ptr = new int(1);
  dst.bits = src.bits;
  return Cell(dst);
}

Cell symbolic_overwrite_leak_bad(unsigned char byte) {
  Cell src;
  src.ptr = new int(1);
  src.bits = byte;
  return Cell(src);
}

void construct_zero(unsigned long* bits) { *bits = 0; }

Cell placement_overwrite_leak_bad() {
  Cell src;
  src.ptr = new int(1);
  construct_zero(&src.bits);
  return Cell(src);
}

void FP_active_pointer_copy_assigned_ok(Cell& to) {
  Cell from;
  from.ptr = new int(3);
  to = from;
}

int pointer_copied_null_bad() {
  Cell from;
  from.ptr = nullptr;
  Cell to = from;
  return *to.ptr;
}

// The copy returned takes the integer, so the pointer leaks with the local.
Cell integer_member_returned_leak_bad() {
  Cell u;
  u.ptr = new int(3);
  u.bits = 0;
  return u;
}

// An assignment does what its translation, an unknown call, does before the
// copy: pointers to the old cells of the destination see unknown values.
int assignment_updates_alias_ok() {
  int x = 1;
  Cell src;
  src.ptr = &x;
  Cell dst;
  dst.ptr = nullptr;
  int** alias = &dst.ptr;
  dst = src;
  return **alias;
}

int self_assignment_keeps_alias_ok() {
  int x = 1;
  Cell src;
  src.ptr = nullptr;
  int** alias = &src.ptr;
  src = src;
  *alias = &x;
  return *src.ptr;
}

struct Slots {
  Cell slots[1];
};

void copy_slot(Slots& dst, const Slots& src) { dst.slots[0] = src.slots[0]; }

int summary_updates_alias_ok() {
  Slots src;
  int x = 1;
  src.slots[0].ptr = &x;
  Slots dst;
  dst.slots[0].ptr = nullptr;
  int** alias = &dst.slots[0].ptr;
  copy_slot(dst, src);
  return **alias;
}

// An address converted to an integer narrower than a pointer still owns memory.
union Narrow {
  unsigned part;
  float tag;
};

Narrow narrowed_address_copy_constructed_leak_bad() {
  Narrow from;
  unsigned long address = reinterpret_cast<unsigned long>(new int(3));
  from.part = static_cast<unsigned>(address);
  from.tag = 0;
  Narrow to(from);
  return to;
}

Narrow narrowed_address_move_constructed_leak_bad() {
  Narrow from;
  unsigned long address = reinterpret_cast<unsigned long>(new int(3));
  from.part = static_cast<unsigned>(address);
  from.tag = 0;
  Narrow to(static_cast<Narrow&&>(from));
  return to;
}

void narrowed_address_copy_assigned_leak_bad(Narrow& to) {
  Narrow from;
  unsigned long address = reinterpret_cast<unsigned long>(new int(3));
  from.part = static_cast<unsigned>(address);
  from.tag = 0;
  to = from;
}

// So does a file descriptor in an integer member.
union FdOrShort {
  int fd;
  short s;
};

FdOrShort dormant_fd_copy_constructed_leak_bad() {
  FdOrShort u;
  u.fd = open("f", 0);
  u.s = 0;
  FdOrShort v = u;
  return v;
}

FdOrShort dormant_fd_move_constructed_leak_bad() {
  FdOrShort u;
  u.fd = open("f", 0);
  u.s = 0;
  FdOrShort v = static_cast<FdOrShort&&>(u);
  return v;
}

void dormant_fd_copy_assigned_leak_bad(FdOrShort* out) {
  FdOrShort u;
  u.fd = open("f", 0);
  u.s = 0;
  *out = u;
}

void active_fd_copied_not_closed_leak_bad() {
  FdOrShort u;
  u.fd = open("f", 0);
  FdOrShort v = u;
}

int FP_active_fd_copied_then_closed_ok() {
  FdOrShort u;
  u.fd = open("f", 0);
  FdOrShort v = u;
  if (v.fd >= 0) {
    close(v.fd);
  }
  return 0;
}

// Two structs may be read through one another in their common initial sequence,
// but the copy takes only the member written last.
struct First {
  int kind;
};

struct Second {
  int kind;
};

union Common {
  First first;
  Second second;
};

int common_initial_sequence_copied_zero_bad() {
  Common from;
  from.first.kind = 1;
  from.second.kind = 0;
  Common to = from;
  if (to.first.kind == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FP_common_initial_sequence_copied_ok() {
  Common from;
  from.first.kind = 0;
  from.second.kind = 1;
  Common to = from;
  if (to.first.kind != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct HeadA {
  int* p;
};

struct HeadB {
  int* q;
};

struct WithHeadA {
  HeadA head;
  long a;
};

struct WithHeadB {
  HeadB head;
  char c;
};

union Heads {
  WithHeadA a;
  WithHeadB b;
};

int switched_member_copied_ok() {
  int x = 0;
  Heads from;
  from.a.head.p = nullptr;
  from.b.head.q = &x;
  Heads to = from;
  return *to.a.head.p;
}

// The members of a union nested in a member are copied the same way.
union InnerView {
  long word;
  struct {
    long check;
  } view;
};

union OuterView {
  InnerView inner;
  char tag;
};

int nested_switched_member_copied_ok() {
  OuterView from;
  from.inner.view.check = 0;
  from.inner.word = 1;
  OuterView to = from;
  if (to.inner.view.check == 0) {
    return 0;
  }
  return 1;
}

int nested_member_copied_zero_bad() {
  OuterView from;
  from.inner.word = 0;
  OuterView to = from;
  if (to.inner.word == 0) {
    int* p = nullptr;
    return *p;
  }
  return 1;
}

// The unions of a class copied implicitly are copied with it, but not those
// copied by code written by the user, nor those in arrays, and a self-copy
// copies nothing.
union WordOrPointer {
  int* ptr;
  unsigned long word;
};

struct HoldsUnion {
  WordOrPointer u;
};

struct HoldsUnionArray {
  WordOrPointer u[1];
};

void self_enclosing_assignment_ok() {
  HoldsUnion x;
  x.u.ptr = new int(0);
  x = x;
  delete x.u.ptr;
}

HoldsUnion copy_holding(const HoldsUnion& x) { return x; }

HoldsUnionArray copy_holding_array(const HoldsUnionArray& x) { return x; }

HoldsUnion pointer_member_overwrite_leak_bad() {
  HoldsUnion x;
  x.u.ptr = new int(0);
  unsigned long* p = &x.u.word;
  new (p) unsigned long(0);
  return copy_holding(x);
}

HoldsUnionArray array_placement_overwrite_leak_bad() {
  HoldsUnionArray x;
  x.u[0].ptr = new int(0);
  unsigned long* p = &x.u[0].word;
  new (p) unsigned long(0);
  return copy_holding_array(x);
}

struct ExplicitInner {
  WordOrPointer u;
  ExplicitInner() { u.ptr = nullptr; }
  ExplicitInner(const ExplicitInner&) { u.ptr = new int(7); }
  ExplicitInner& operator=(const ExplicitInner&) {
    u.ptr = new int(7);
    return *this;
  }
};

struct ImplicitOuter {
  ExplicitInner inner;
};

void nested_explicit_copy_ok() {
  ImplicitOuter a;
  ImplicitOuter b(a);
  a.inner.u.ptr = nullptr;
  delete b.inner.u.ptr;
}

void nested_explicit_assignment_ok() {
  ImplicitOuter a, b;
  b = a;
  a.inner.u.ptr = nullptr;
  delete b.inner.u.ptr;
}

// A union whose copy would copy more than four values, counting its nested
// members, or that has an array member, keeps the translation of its copy.
union Wide {
  float ratio;
  struct {
    int a;
    int b;
    int c;
    int d;
  } words;
};

int FP_wide_union_copied_ok() {
  Wide from;
  from.words.a = 1;
  Wide to = from;
  if (to.words.a != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// An operation declared [= default] is defined like an implicit one, but the AST
// that Infer reads does not mark it as implicit, so it still copies nothing.
union DefaultedCopy {
  int value;
  float ratio;
  DefaultedCopy() = default;
  DefaultedCopy(const DefaultedCopy&) = default;
};

int FP_defaulted_copy_ok() {
  DefaultedCopy from;
  from.value = 1;
  DefaultedCopy to = from;
  if (to.value != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A status whose code lives in a union of four values, returned by copy from a
// local, tells whether a member was created.
enum class Code { Ok, NotReady };

class Status {
 public:
  Status(Code code) {
    data_.parts.code = code;
    data_.parts.salt = 0;
    data_.parts.index = 0;
  }
  bool is_ok() const { return data_.parts.code == Code::Ok; }

 private:
  union Data {
    struct Parts {
      Code code;
      unsigned char salt;
      int index;
    } parts;
    unsigned word;
  } data_;
};

struct Owner {
  int* p_ = nullptr;

  Status create(bool fail) {
    Status status(Code::Ok);
    if (fail) {
      status = Status(Code::NotReady);
    }
    if (!status.is_ok()) {
      return status;
    }
    p_ = new int(0);
    return Status(Code::Ok);
  }

  // copied after an assignment, whose unknown call leaves no cell known to hold
  // the value of its member: the copy takes nothing
  int FP_status_returned_by_copy_ok(bool fail) {
    if (p_ == nullptr) {
      Status status = create(fail);
      if (!status.is_ok()) {
        return 0;
      }
    }
    return *p_;
  }

  int status_not_checked_bad(bool fail) {
    if (p_ == nullptr) {
      create(fail);
    }
    return *p_;
  }
};

} // namespace union_overlap
