/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <exception>
#include <string>
#include <utility>

namespace unnecessary_copy_exception_ptr {

// std::exception_ptr is a handle to a reference-counted exception object, so a
// copy only increments the count. libc++ declares a copy constructor, a copy
// assignment and a destructor for it and no move operations, so each std::move
// below still copies. None of these copies is worth a report.

class MovedIntoField_Ok {
 public:
  explicit MovedIntoField_Ok(std::exception_ptr cause)
      : cause_(std::move(cause)) {}
  std::exception_ptr cause_;
};

class MovedIntoBase_Ok : public MovedIntoField_Ok {
 public:
  explicit MovedIntoBase_Ok(std::exception_ptr cause)
      : MovedIntoField_Ok(std::move(cause)) {}
};

class CopiedIntoBase_Ok : public MovedIntoField_Ok {
 public:
  explicit CopiedIntoBase_Ok(std::exception_ptr cause)
      : MovedIntoField_Ok(cause) {}
};

void moved_into_parameter_ok(std::exception_ptr p) {
  MovedIntoBase_Ok e(std::move(p));
}

void copied_into_parameter_ok(std::exception_ptr p) { CopiedIntoBase_Ok e(p); }

void moved_into_assigned_field_ok(MovedIntoField_Ok& e, std::exception_ptr p) {
  e.cause_ = std::move(p);
}

bool copied_into_local_ok() {
  std::exception_ptr p = std::current_exception();
  std::exception_ptr q = p;
  return q != nullptr;
}

// Controls: the same shapes with types that are not cheap to copy are still
// reported.

class StringCopiedIntoField_Bad {
 public:
  explicit StringCopiedIntoField_Bad(std::string s) : s_(s) {}
  std::string s_;
};

// A user type with the copy-only reference-counting shape of libc++'s
// exception_ptr: adding move operations to it would remove the copy, so the
// report stays.
struct Handle {
  void* p_;
  explicit Handle(void* p);
  Handle(const Handle&);
  Handle& operator=(const Handle&);
  ~Handle();
};

class HandleBase {
 public:
  explicit HandleBase(Handle h);
};

class HandleMovedIntoBase_Bad : public HandleBase {
 public:
  explicit HandleMovedIntoBase_Bad(Handle h) : HandleBase(std::move(h)) {}
};

void handle_moved_into_parameter_bad(void* p) {
  Handle h(p);
  HandleMovedIntoBase_Bad b(std::move(h));
}

// Copies from a const exception_ptr parameter are not worth a report either:
// for other types, the check suggests removing the const so that the copy
// becomes a move, but exception_ptr has no move operations, so it would still
// copy.

void const_source_assigned_to_field_ok(MovedIntoField_Ok& e,
                                       const std::exception_ptr p) {
  e.cause_ = p;
}

void take_by_value(std::exception_ptr p);

void const_source_passed_by_value_ok(const std::exception_ptr p) {
  take_by_value(p);
}

} // namespace unnecessary_copy_exception_ptr
