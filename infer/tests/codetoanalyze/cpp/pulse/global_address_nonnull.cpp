/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace global_address_nonnull {

struct Flags {
  static bool enabled;
  static int* pointer;
};
extern bool global_enabled;
extern int* global_pointer;
extern bool weak_enabled __attribute__((weak));

bool static_if_equal(const bool* candidate) {
  if (candidate == &Flags::enabled) {
    return Flags::enabled;
  }
  return false;
}

bool global_if_equal(const bool* candidate) {
  if (candidate == &global_enabled) {
    return global_enabled;
  }
  return false;
}

// A null actual cannot equal the address of ordinary global storage. Applying
// either callee's summary must preserve that fact without a caller-side read.
bool static_alias_ok() { return static_if_equal(nullptr); }
bool global_alias_ok() { return global_if_equal(nullptr); }

// Ordinary evaluation of each address must establish the same fact before
// summary application. These are positive twins of the two cases above.
bool static_alias_guard_ok() {
  if (&Flags::enabled) {
    return static_if_equal(nullptr);
  }
  return false;
}

bool global_alias_guard_ok() {
  if (&global_enabled) {
    return global_if_equal(nullptr);
  }
  return false;
}

int null_pointer_bad() {
  int* pointer = nullptr;
  return *pointer;
}

int read_pointer(int* pointer) { return *pointer; }

// The contents of a pointer-valued global can still be null.
int global_null_value_bad() {
  global_pointer = nullptr;
  return read_pointer(global_pointer);
}

int static_null_value_bad() {
  Flags::pointer = nullptr;
  return read_pointer(Flags::pointer);
}

// An unresolved weak symbol's address may be null.
bool weak_if_equal(const bool* candidate) {
  if (candidate == &weak_enabled) {
    return weak_enabled;
  }
  return false;
}

bool weak_alias_bad() { return weak_if_equal(nullptr); }

// A weak symbol defined in this translation unit has storage.
bool weak_defined __attribute__((weak)) = true;

int weak_definition_address_ok() {
  bool* p = &weak_defined;
  if (p == nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// Reading a global must not constrain unrelated pointers.
int null_after_global_read_bad() {
  (void)Flags::enabled;
  int* pointer = nullptr;
  return *pointer;
}

} // namespace global_address_nonnull
