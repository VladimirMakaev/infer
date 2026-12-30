/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A constexpr object whose destructor is not trivial can be destroyed explicitly at run time, and
// its destructor and the functions it calls can write it then.

namespace unknown_call_constexpr_destructor {

struct UnknownWrite;

void destroy_with_unknown_write_bad(UnknownWrite* self);

struct UnknownWrite {
  int flag;
  constexpr ~UnknownWrite() {
    if (!__builtin_is_constant_evaluated()) {
      destroy_with_unknown_write_bad(this);
    }
  }
};

constexpr UnknownWrite kUnknownWrite{0};

void write_flag(UnknownWrite* object); // unknown

void destroy_with_unknown_write_bad(UnknownWrite* self) {
  if (self == &kUnknownWrite && self->flag == 0) {
    write_flag(self);
    if (self->flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

struct KnownWrite;

void destroy_with_known_write_bad(KnownWrite* self);

struct KnownWrite {
  int flag;
  constexpr ~KnownWrite() {
    if (!__builtin_is_constant_evaluated()) {
      destroy_with_known_write_bad(this);
    }
  }
};

thread_local constexpr KnownWrite kKnownWrite{0};

void set_flag_if_zero(KnownWrite* object) {
  if (object->flag == 0) {
    object->flag = 1;
  }
}

void destroy_with_known_write_bad(KnownWrite* self) {
  if (self == &kKnownWrite && self->flag == 0) {
    set_flag_if_zero(self);
    if (self->flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

void destroy_constants() {
  kUnknownWrite.~UnknownWrite();
  kKnownWrite.~KnownWrite();
}

} // namespace unknown_call_constexpr_destructor
