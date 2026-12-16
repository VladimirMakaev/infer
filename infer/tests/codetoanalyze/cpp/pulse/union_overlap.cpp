/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The copy and move operations that the compiler defines for a union copy its
// object representation, whichever member is active: the copy takes the values
// of the member written last. So does the implicit copy of a trivially copyable
// class for the unions it holds.

#include <new>

extern "C" int open(const char* path, int flags, ...);
extern "C" int close(int fd);
extern "C" void unknown_fill(void* p);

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

// An anonymous union member of a class is copied with the class.
struct Tagged {
  int kind;
  union {
    int value;
    float ratio;
  };
};

int anonymous_union_copied_ok() {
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

int anonymous_union_assigned_ok() {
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

// The fields of the base class of a member are copied with it.
struct BasePointer {
  int* ptr;
};

struct DerivedPointer : BasePointer {
  int extra;
};

union WithBase {
  DerivedPointer derived;
  long bits;
};

int base_class_field_copied_ok() {
  int x = 7;
  WithBase from;
  from.derived.ptr = &x;
  from.derived.extra = 1;
  WithBase to = from;
  if (to.derived.ptr == nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int base_class_field_copied_null_bad() {
  WithBase from;
  from.derived.ptr = nullptr;
  from.derived.extra = 1;
  WithBase to = from;
  return *to.derived.ptr;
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
// a member nor a value of the callers, which the source keeps.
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
  if (to.inner.word != 1) {
    int* p = nullptr;
    return *p;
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

// The unions of a trivially copyable class are copied with it, but not those of
// a class copied by code written by the user, nor those in arrays, and a
// self-copy copies nothing.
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

  // the copy after the assignment takes what the assignment copied
  int status_returned_by_copy_ok(bool fail) {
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

// The copy keeps the effects of the call that it models: the defined copy
// constructor initializes nothing.
union Value {
  int* p;
  long bits;
};

int copy_initializes_original_pointee_bad() {
  int x;
  Value source;
  source.p = &x;
  Value destination = source;
  return *source.p;
}

int copy_initializes_dormant_pointee_bad() {
  int x;
  Value source;
  source.p = &x;
  source.bits = 1;
  Value destination = source;
  return x;
}

int copy_initializes_original_pointee_ok() {
  int x = 7;
  Value source;
  source.p = &x;
  Value destination = source;
  return *source.p;
}

// A class that is not trivially copyable runs code of the user in its copy, eg
// a member's copy constructor that changes the source after the union was copied,
// or one picked by overload resolution: its unions keep the translation.
struct Rewrite {
  Value* source;
  int* replacement;

  Rewrite(Value* source, int* replacement)
      : source(source), replacement(replacement) {}

  Rewrite(const Rewrite& rhs)
      : source(rhs.source), replacement(rhs.replacement) {
    source->p = replacement;
  }
};

struct Envelope {
  Value payload;
  Rewrite tail;
};

int enclosing_copy_before_source_mutation_bad() {
  int x = 7;
  Envelope source{{nullptr}, {nullptr, &x}};
  source.tail.source = &source.payload;
  Envelope destination = source;
  if (destination.payload.p != nullptr) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int enclosing_copy_before_source_mutation_ok() {
  int x = 7;
  Envelope source{{&x}, {nullptr, nullptr}};
  source.tail.source = &source.payload;
  Envelope destination = source;
  source.tail.replacement = &x;
  return *destination.payload.p;
}

struct Payload {
  Value u;
  int* replacement;

  Payload(int* p, int* replacement) : u{p}, replacement(replacement) {}

  template <typename T>
  Payload(T& source) : u{source.replacement}, replacement(source.replacement) {}
};

struct NonConstCopy {
  NonConstCopy() {}
  NonConstCopy(NonConstCopy&) {}
};

struct Box {
  Payload payload;
  NonConstCopy non_const;
};

int templated_member_copy_bad() {
  int x = 7;
  Box src{{&x, nullptr}, {}};
  Box dst = src;
  return *dst.payload.u.p;
}

int templated_member_copy_ok() {
  int x = 7;
  Box src{{nullptr, &x}, {}};
  Box dst = src;
  src.payload.replacement = nullptr;
  return *dst.payload.u.p;
}

// A write to the storage of the union through another type, inline or in a
// callee, comes after the member's write.
int direct_representation_alias_bad() {
  int x = 7;
  Value source;
  source.p = &x;
  *reinterpret_cast<int**>(&source) = nullptr;
  Value destination = source;
  if (destination.p != nullptr) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int direct_representation_alias_ok() {
  int x = 7;
  Value source;
  source.p = nullptr;
  *reinterpret_cast<int**>(&source) = &x;
  Value destination = source;
  return *destination.p;
}

void set_slot(int** slot, int* value) { *slot = value; }

void set_through_void(void* p, int* x) { *static_cast<int**>(p) = x; }

int summary_representation_alias_bad() {
  int x = 7;
  Value source;
  source.p = &x;
  set_slot(reinterpret_cast<int**>(&source), nullptr);
  Value destination = source;
  if (destination.p != nullptr) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int summary_representation_alias_ok() {
  int x = 7;
  Value source;
  source.p = nullptr;
  set_slot(reinterpret_cast<int**>(&source), &x);
  Value destination = source;
  return *destination.p;
}

int void_write_in_callee_then_copy_ok() {
  int x = 7;
  Value source;
  source.p = nullptr;
  set_through_void(&source, &x);
  Value destination = source;
  return *destination.p;
}

union OtherValue {
  int* q;
  long l;
};

int other_union_alias_write_then_copy_ok() {
  int x = 7;
  Value source;
  source.p = nullptr;
  reinterpret_cast<OtherValue*>(&source)->q = &x;
  Value destination = source;
  return *destination.p;
}

int explicitly_addressed_member_ok() {
  int x = 7;
  Value source;
  source.p = nullptr;
  set_slot(&source.p, &x);
  Value destination = source;
  return *destination.p;
}

struct ValueHolder {
  int tag;
  Value value;
};

int holder_void_write_then_copy_ok() {
  int x = 7;
  ValueHolder a;
  a.value.p = nullptr;
  set_through_void(&a.value, &x);
  ValueHolder b = a;
  return *b.value.p;
}

// So does a write through an enclosing object: the other member of an enclosing
// union, read through its common initial sequence, or the enclosing object seen
// as another type.
struct FirstValue {
  Value cell;
};

struct SecondValue {
  Value cell;
};

union TwoValues {
  FirstValue first;
  SecondValue second;
};

int common_initial_sequence_read_after_other_member_ok() {
  int x = 7;
  TwoValues source;
  source.first.cell.p = nullptr;
  source.second.cell.p = &x;
  Value copied = source.first.cell;
  return *copied.p;
}

void retag(TwoValues& source, int* replacement) {
  source.second.cell.bits = 0;
  source.second.cell.p = replacement;
}

int nested_tied_writes_bad() {
  int x = 7;
  TwoValues source;
  source.first.cell.p = &x;
  retag(source, nullptr);
  TwoValues destination = source;
  Value copied = destination.first.cell;
  if (copied.p != nullptr) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int nested_tied_writes_ok() {
  int x = 7;
  TwoValues source;
  source.first.cell.p = nullptr;
  retag(source, &x);
  TwoValues destination = source;
  Value copied = destination.first.cell;
  return *copied.p;
}

int enclosing_alias_write_then_copy_ok() {
  int x = 7;
  FirstValue a;
  a.cell.p = nullptr;
  reinterpret_cast<SecondValue*>(&a)->cell.p = &x;
  Value copied = a.cell;
  return *copied.p;
}

int enclosing_alias_write_then_class_copy_ok() {
  int x = 7;
  FirstValue a;
  a.cell.p = nullptr;
  reinterpret_cast<SecondValue*>(&a)->cell.p = &x;
  FirstValue b = a;
  return *b.cell.p;
}

// The class copy takes the union written last, whatever happens to its other
// fields.
int class_copy_after_other_field_null_bad() {
  ValueHolder a;
  a.value.p = nullptr;
  a.tag = 1;
  ValueHolder b = a;
  return *b.value.p;
}

int class_assignment_null_bad() {
  int x = 7;
  ValueHolder a;
  a.value.p = nullptr;
  ValueHolder b;
  b.value.p = &x;
  b = a;
  return *b.value.p;
}

int placement_copy_null_bad() {
  Value a;
  a.p = nullptr;
  Value b;
  b.bits = 5;
  new (&b) Value(a);
  return *b.p;
}

// A callee's unknown effect after its write leaves no known value.
void set_then_fill(Value* v, int* x) {
  v->p = x;
  unknown_fill(v);
}

int callee_unknown_after_write_ok() {
  int x = 7;
  Value u;
  u.p = &x;
  set_then_fill(&u, nullptr);
  Value v = u;
  if (v.p == nullptr) {
    return 0;
  }
  return *v.p;
}

// A value of the callers is not copied, even when written here: at a caller it
// may be memory that only the source owns.
Value forwarded(int* caller_value) {
  Value source;
  source.p = caller_value;
  set_slot(reinterpret_cast<int**>(&source), nullptr);
  Value destination = source;
  return destination;
}

Value inactive_caller_allocation_leak_bad() {
  int* owner = new int(7);
  return forwarded(owner);
}

Value always_forwarded(int* caller_value) {
  Value source;
  source.p = caller_value;
  Value destination = source;
  return destination;
}

int FN_caller_value_copy_bad() {
  Value destination = always_forwarded(nullptr);
  return *destination.p;
}

// A value converted into a member, or into a variable before that, may be stored
// as it was before the conversion, eg 2 into a bool: the only integers copied
// are 0 and 1, which every conversion keeps.
union Flag {
  bool b;
  int other;
};

void converted_bool_copy_bad() {
  int n = 2;
  Flag u;
  u.b = n;
  Flag v = u;
  if (v.b == true) {
    int* p = nullptr;
    *p = 1;
  }
}

int canonical_bool_copy_ok() {
  Flag u;
  u.b = true;
  Flag v = u;
  if (v.b != true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

union Byte {
  unsigned char n;
  int other;
};

void narrowed_byte_copy_zero_bad() {
  unsigned n = 256;
  Byte u;
  u.n = n;
  Byte v = u;
  if (v.n == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

int narrowed_byte_copy_ok() {
  unsigned n = 256;
  Byte u;
  u.n = n;
  Byte v = u;
  if (v.n == 256u) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

enum class SmallCode : unsigned char { Zero, One };

union SmallCodeCell {
  SmallCode code;
  void* other;
};

void enum_narrowing_copy_zero_bad() {
  int n = 256;
  SmallCodeCell s;
  s.code = static_cast<SmallCode>(n);
  SmallCodeCell d = s;
  if (d.code == SmallCode::Zero) {
    int* p = nullptr;
    *p = 1;
  }
}

enum class SignedSmallCode : signed char { Zero, One };

union SignedSmallCodeCell {
  SignedSmallCode code;
  void* other;
};

void signed_enum_narrowing_copy_zero_bad() {
  int n = 256;
  SignedSmallCodeCell s;
  s.code = static_cast<SignedSmallCode>(n);
  SignedSmallCodeCell d = s;
  if (d.code == SignedSmallCode::Zero) {
    int* p = nullptr;
    *p = 1;
  }
}

union HalfCell {
  __fp16 number;
  void* other;
};

void half_rounding_copy_bad() {
  int n = 2049;
  HalfCell s;
  s.number = n;
  HalfCell d = s;
  if (static_cast<int>(d.number) == 2048) {
    int* p = nullptr;
    *p = 1;
  }
}

union Integer {
  int number;
  void* other;
};

void int_after_bool_copy_one_bad() {
  int n = 2;
  bool intermediate = n;
  Integer s;
  s.number = intermediate;
  Integer d = s;
  if (d.number == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void int_after_float_copy_bad() {
  int n = 16777217;
  float intermediate = n;
  Integer s;
  s.number = intermediate;
  Integer d = s;
  if (d.number == 16777216) {
    int* p = nullptr;
    *p = 1;
  }
}

int int_one_copy_ok() {
  Integer s;
  s.number = 1;
  Integer d = s;
  if (d.number != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FP_int_constant_copy_ok() {
  Integer s;
  s.number = 7;
  Integer d = s;
  if (d.number != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A write through an address computed from the storage, eg at an offset of an
// enclosing object, is not in the heap: nothing is copied.
struct OffsetPayload {
  long tag;
  int* p;
};

union OffsetNested {
  OffsetPayload data;
  int other;
};

void memcpy_member_offset_bad() {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = &x;
  int* p = nullptr;
  __builtin_memcpy(reinterpret_cast<unsigned char*>(&s.data) +
                       __builtin_offsetof(OffsetPayload, p),
                   &p,
                   sizeof p);
  OffsetNested d = s;
  if (d.data.p == nullptr) {
    int* q = nullptr;
    *q = 1;
  }
}

int memcpy_offset_then_deref_ok() {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = nullptr;
  int* p = &x;
  __builtin_memcpy(reinterpret_cast<unsigned char*>(&s.data) +
                       __builtin_offsetof(OffsetPayload, p),
                   &p,
                   sizeof p);
  OffsetNested d = s;
  return *d.data.p;
}

int memcpy_enclosing_offset_then_deref_ok() {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = nullptr;
  int* p = &x;
  __builtin_memcpy(reinterpret_cast<unsigned char*>(&s) +
                       __builtin_offsetof(OffsetPayload, p),
                   &p,
                   sizeof p);
  OffsetNested d = s;
  return *d.data.p;
}

int memcpy_unrelated_offset_copy_null_bad() {
  long other[2];
  int* p = nullptr;
  __builtin_memcpy(reinterpret_cast<unsigned char*>(other) + sizeof(long),
                   &p,
                   sizeof p);
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = nullptr;
  OffsetNested d = s;
  return *d.data.p;
}

// A callee's summary keeps how the address that it wrote through was computed
// from the storage: nothing is copied either.
void set_at_offset(OffsetNested* s, int* p) {
  __builtin_memcpy(reinterpret_cast<unsigned char*>(&s->data) +
                       __builtin_offsetof(OffsetPayload, p),
                   &p,
                   sizeof p);
}

void callee_offset_write_then_copy_bad() {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = &x;
  set_at_offset(&s, nullptr);
  OffsetNested d = s;
  if (d.data.p == nullptr) {
    int* q = nullptr;
    *q = 1;
  }
}

int callee_offset_write_then_copy_ok() {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = nullptr;
  set_at_offset(&s, &x);
  OffsetNested d = s;
  return *d.data.p;
}

// So does a write through an address computed with bitwise operations, inline
// or in a callee: with the low bits of an aligned object, or masked twice.
struct alignas(32) OffsetBox {
  OffsetNested payload;
};

void memcpy_or_offset_bad() {
  int x = 1;
  OffsetBox b;
  b.payload.data.tag = 0;
  b.payload.data.p = &x;
  int* p = nullptr;
  __UINTPTR_TYPE__ address = reinterpret_cast<__UINTPTR_TYPE__>(&b) |
                             __builtin_offsetof(OffsetPayload, p);
  __builtin_memcpy(reinterpret_cast<void*>(address), &p, sizeof p);
  OffsetNested d = b.payload;
  if (d.data.p == nullptr) {
    int* q = nullptr;
    *q = 1;
  }
}

int memcpy_or_offset_ok() {
  int x = 1;
  OffsetBox b;
  b.payload.data.tag = 0;
  b.payload.data.p = nullptr;
  int* p = &x;
  __UINTPTR_TYPE__ address = reinterpret_cast<__UINTPTR_TYPE__>(&b) |
                             __builtin_offsetof(OffsetPayload, p);
  __builtin_memcpy(reinterpret_cast<void*>(address), &p, sizeof p);
  OffsetNested d = b.payload;
  return *d.data.p;
}

void set_at_or_offset(OffsetBox& b, int* p) {
  __UINTPTR_TYPE__ address = reinterpret_cast<__UINTPTR_TYPE__>(&b) |
                             __builtin_offsetof(OffsetPayload, p);
  __builtin_memcpy(reinterpret_cast<void*>(address), &p, sizeof p);
}

void callee_or_offset_write_then_copy_bad() {
  int x = 1;
  OffsetBox b;
  b.payload.data.tag = 0;
  b.payload.data.p = &x;
  set_at_or_offset(b, nullptr);
  OffsetNested d = b.payload;
  if (d.data.p == nullptr) {
    int* q = nullptr;
    *q = 1;
  }
}

int callee_or_offset_write_then_copy_ok() {
  int x = 1;
  OffsetBox b;
  b.payload.data.tag = 0;
  b.payload.data.p = nullptr;
  set_at_or_offset(b, &x);
  OffsetNested d = b.payload;
  return *d.data.p;
}

void memcpy_xor_twice_bad(__UINTPTR_TYPE__ mask) {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = &x;
  int* p = nullptr;
  __UINTPTR_TYPE__ tagged = reinterpret_cast<__UINTPTR_TYPE__>(&s.data.p) ^ mask;
  __builtin_memcpy(reinterpret_cast<void*>(tagged ^ mask), &p, sizeof p);
  OffsetNested d = s;
  if (d.data.p == nullptr) {
    int* q = nullptr;
    *q = 1;
  }
}

int memcpy_xor_twice_ok(__UINTPTR_TYPE__ mask) {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = nullptr;
  int* p = &x;
  __UINTPTR_TYPE__ tagged = reinterpret_cast<__UINTPTR_TYPE__>(&s.data.p) ^ mask;
  __builtin_memcpy(reinterpret_cast<void*>(tagged ^ mask), &p, sizeof p);
  OffsetNested d = s;
  return *d.data.p;
}

void set_through_xor_twice(int** slot, int* p, __UINTPTR_TYPE__ mask) {
  __UINTPTR_TYPE__ tagged = reinterpret_cast<__UINTPTR_TYPE__>(slot) ^ mask;
  __builtin_memcpy(reinterpret_cast<void*>(tagged ^ mask), &p, sizeof p);
}

void callee_xor_twice_write_then_copy_bad(__UINTPTR_TYPE__ mask) {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = &x;
  set_through_xor_twice(&s.data.p, nullptr, mask);
  OffsetNested d = s;
  if (d.data.p == nullptr) {
    int* q = nullptr;
    *q = 1;
  }
}

int callee_xor_twice_write_then_copy_ok(__UINTPTR_TYPE__ mask) {
  int x = 1;
  OffsetNested s;
  s.data.tag = 0;
  s.data.p = nullptr;
  set_through_xor_twice(&s.data.p, &x, mask);
  OffsetNested d = s;
  return *d.data.p;
}

// The objects that contain the source are found from its expression, up to a
// variable, an allocation or an object of the callers. An object reached
// through a local pointer into another object is not copied.
struct ValueBox {
  Value value;
};

struct BoxHolder {
  int tag;
  ValueBox box;
};

int copy_through_parameter_null_bad(ValueBox& box) {
  box.value.p = nullptr;
  Value copied = box.value;
  return *copied.p;
}

int copy_through_local_reference_null_bad() {
  ValueBox box;
  box.value.p = nullptr;
  ValueBox& alias = box;
  Value copied = alias.value;
  return *copied.p;
}

int FN_copy_through_member_reference_null_bad() {
  BoxHolder holder;
  holder.box.value.p = nullptr;
  ValueBox& inner = holder.box;
  Value copied = inner.value;
  return *copied.p;
}

// A class holding more than eight such unions is not looked at.
struct EightValues {
  Value u0, u1, u2, u3, u4, u5, u6, u7;
};

int eight_unions_class_copy_null_bad() {
  EightValues source;
  source.u0.p = nullptr;
  EightValues copied = source;
  return *copied.u0.p;
}

struct NineValues {
  Value u0, u1, u2, u3, u4, u5, u6, u7, u8;
};

int FN_nine_unions_class_copy_null_bad() {
  NineValues source;
  source.u0.p = nullptr;
  NineValues copied = source;
  return *copied.u0.p;
}

} // namespace union_overlap
