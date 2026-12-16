/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The copy and move operations that the compiler defines for a union copy its
// object representation, whichever member is active.

namespace union_copy {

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

// The copy transfers the object representation, not the value of a member: it
// is no use of the members of the source that hold no value.
float copy_of_other_member_ok() {
  Number from;
  from.ratio = 0.5f;
  Number to = from;
  return to.ratio;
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

// Members that are arrays or bit-fields are copied too.
union WithArray {
  int values[2];
  float ratio;
};

int array_member_copied_ok() {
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

union Nibbles {
  struct {
    unsigned lo : 4;
    unsigned hi : 4;
  } halves;
  unsigned char byte;
};

int bitfield_member_copied_ok() {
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

// A union with a member that may hold an address is not copied: as Infer models
// each member as a separate field, an inactive pointer would be handed to the
// destination, which would then seem to keep alive what it points to. Its copy
// constructor copies nothing and its copy assignment is left undefined.
union Cell {
  int* ptr;
  unsigned long bits;
};

Cell inactive_pointer_copy_constructed_leak_bad() {
  Cell from;
  from.ptr = new int(3);
  from.bits = 0;
  Cell to(from);
  return to;
}

Cell inactive_pointer_move_constructed_leak_bad() {
  Cell from;
  from.ptr = new int(3);
  from.bits = 0;
  Cell to(static_cast<Cell&&>(from));
  return to;
}

void inactive_pointer_copy_assigned_leak_bad(Cell& to) {
  Cell from;
  from.ptr = new int(3);
  from.bits = 0;
  to = from;
}

void FP_active_pointer_copy_assigned_ok(Cell& to) {
  Cell from;
  from.ptr = new int(3);
  to = from;
}

int FN_pointer_copied_null_bad() {
  Cell from;
  from.ptr = nullptr;
  Cell to = from;
  return *to.ptr;
}

// An array too long to be copied element by element would be copied as a whole,
// which keeps the elements that the destination held: such a union is not copied.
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

// Two structs may be read through one another in their common initial sequence,
// whichever was written, but Infer models them as separate fields: a union two of
// whose members begin with the same type is not copied either.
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

int common_initial_sequence_moved_zero_bad() {
  Common from;
  from.first.kind = 1;
  from.second.kind = 0;
  Common to;
  to.first.kind = 1;
  to = static_cast<Common&&>(from);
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

// Copying every member of a union copies more values than it holds, so a union
// whose copy loads more than four values, counting its nested members, or goes
// through more than sixteen fields and array elements, is not copied either.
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
// that Infer reads does not mark it as defaulted, so its translation still has no
// copy effect.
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

} // namespace union_copy
