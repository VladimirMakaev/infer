/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The copy and move operations that the compiler defines for a union copy its
// object representation, whichever member is active.

namespace union_copy {

union Pointer {
  int* ptr;
  long bits;
};

int copy_constructed_null_bad() {
  Pointer from;
  from.ptr = nullptr;
  Pointer to = from;
  return *to.ptr;
}

int move_constructed_null_bad() {
  Pointer from;
  from.ptr = nullptr;
  Pointer to = static_cast<Pointer&&>(from);
  return *to.ptr;
}

int copy_assigned_null_bad(int* p) {
  Pointer from;
  from.ptr = nullptr;
  Pointer to;
  to.ptr = p;
  to = from;
  return *to.ptr;
}

int move_assigned_null_bad(int* p) {
  Pointer from;
  from.ptr = nullptr;
  Pointer to;
  to.ptr = p;
  to = static_cast<Pointer&&>(from);
  return *to.ptr;
}

// The copy replaces the null that the destination held.
int copy_assigned_over_null_ok() {
  int x = 0;
  Pointer from;
  from.ptr = &x;
  Pointer to;
  to.ptr = nullptr;
  to = from;
  return *to.ptr;
}

// Copying a union reads its inactive members too, which is not a use of an
// uninitialized value.
long copy_of_other_member_ok() {
  Pointer from;
  from.bits = 3;
  Pointer to = from;
  return to.bits;
}

// Unions nested in a union or in a struct are copied with the enclosing object.
union Outer {
  Pointer inner;
  char tag;
};

int nested_union_copied_null_bad() {
  Outer from;
  from.inner.ptr = nullptr;
  Outer to = from;
  return *to.inner.ptr;
}

struct Tagged {
  int kind;
  union {
    int* ptr;
    long bits;
  };
};

int anonymous_union_copied_null_bad() {
  Tagged from;
  from.kind = 1;
  from.ptr = nullptr;
  Tagged to = from;
  return *to.ptr;
}

int anonymous_union_assigned_over_null_ok() {
  int x = 0;
  Tagged from;
  from.kind = 1;
  from.ptr = &x;
  Tagged to;
  to.ptr = nullptr;
  to = from;
  return *to.ptr;
}

template <typename T>
union Slot {
  T* ptr;
  long bits;
};

int template_union_copied_null_bad() {
  Slot<int> from;
  from.ptr = nullptr;
  Slot<int> to = from;
  return *to.ptr;
}

// A copy written by the user does what it says, here not copying [ptr].
union UserCopied {
  int* ptr;
  long bits;
  UserCopied() : ptr(nullptr) {}
  UserCopied(const UserCopied&) : bits(0) {}
};

int user_written_copy_ok() {
  UserCopied from;
  UserCopied to = from;
  from.bits = 1;
  return *to.ptr;
}

// Members that are arrays or bit-fields are copied too.
union WithArray {
  int* ptrs[2];
  long bits[2];
};

int array_member_copied_null_bad() {
  WithArray from;
  from.ptrs[0] = nullptr;
  from.ptrs[1] = nullptr;
  WithArray to = from;
  return *to.ptrs[1];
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

// A copy declared [= default] is defined like an implicit one, but the AST that
// Infer reads does not mark it as defaulted, so it is still translated as the
// empty body it has there.
union DefaultedCopy {
  int* ptr;
  long bits;
  DefaultedCopy() = default;
  DefaultedCopy(const DefaultedCopy&) = default;
};

int FN_defaulted_copy_null_bad() {
  DefaultedCopy from;
  from.ptr = nullptr;
  DefaultedCopy to = from;
  return *to.ptr;
}

// A status whose code lives in a union, returned by copy from a local, tells
// whether a member was created.
enum class Code { Ok, NotReady };

class Status {
 public:
  Status(Code code) {
    data_.parts.code = code;
    data_.parts.index = 0;
  }
  bool is_ok() const { return data_.parts.code == Code::Ok; }

 private:
  union Data {
    struct Parts {
      Code code;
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
