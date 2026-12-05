/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The value of a comma expression is its right operand; the left operand is
// evaluated for its side effects only, even when it has a value of its own,
// as in `tag == 1 && (number = integer, true)`.

namespace comma_operator_value {

struct Tagged {
  mutable int tag;
  mutable double number;
  long integer;

  // A tagged number that converts its integer payload when read.
  const double& get() const {
    return (tag == 1 && (tag = 0, number = integer), number);
  }

  double& get_if(bool convert) {
    return (convert ? (number = integer, 1) : 0, number);
  }
};

double read_known_tag_ok(const Tagged& t) {
  if (t.tag == 0 || t.tag == 1) {
    const double& r = t.get();
    return r;
  }
  return 0;
}

double read_without_conversion_ok(Tagged& t) {
  double& r = t.get_if(false);
  return r;
}

double local_reference_ok(Tagged& t) {
  double& r = (t.tag == 1 && (t.number = t.integer, true), t.number);
  return r;
}

int local_value_ok(Tagged& t) {
  int v = (t.tag == 1 && (t.number = t.integer, true), 5);
  if (v != 5) {
    int* p = nullptr;
    return *p;
  }
  return v;
}

// The right operand still decides the value when it is null.
double null_right_operand_bad(Tagged& t) {
  double* p = (t.tag == 1 && (t.number = t.integer, true), nullptr);
  return *p;
}

int local_value_bad(Tagged& t) {
  int v = (t.tag == 1 && (t.number = t.integer, true), 0);
  if (v == 0) {
    int* p = nullptr;
    return *p;
  }
  return v;
}

// Reported only once the right operand is stored: the left one is always true.
int right_operand_reaches_variable_bad(Tagged& t) {
  int v = (true && (t.number = t.integer, true), 0);
  if (v == 0) {
    int* p = nullptr;
    return *p;
  }
  return v;
}

// The temporaries of the left operands live until the end of the full
// expression and are destroyed in the reverse order of their construction.
int storage = 0;
int sink = 0;
int* global_ptr;

struct SetNonnull {
  SetNonnull() {}
  ~SetNonnull() { global_ptr = &storage; }
  int& cell() { return sink; }
  int value() { return 1; }
};

struct SetNull {
  SetNull() {}
  ~SetNull() { global_ptr = nullptr; }
  int& cell() { return sink; }
  int value() { return 1; }
};

int destruction_order_ok() {
  global_ptr = &storage;
  int ignored = (SetNonnull(), SetNull(), 5);
  return *global_ptr;
}

int destruction_order_bad() {
  global_ptr = nullptr;
  int ignored = (SetNull(), SetNonnull(), 5);
  return *global_ptr;
}

// A temporary created for another's constructor completes its construction
// first, so it is destroyed last.
struct SetNullFrom {
  explicit SetNullFrom(const SetNonnull&) {}
  ~SetNullFrom() { global_ptr = nullptr; }
};

struct SetNonnullFrom {
  explicit SetNonnullFrom(const SetNull&) {}
  ~SetNonnullFrom() { global_ptr = &storage; }
};

int nested_destruction_order_ok() {
  global_ptr = &storage;
  int ignored = (SetNullFrom(SetNonnull()), 5);
  return *global_ptr;
}

int nested_destruction_order_bad() {
  global_ptr = &storage;
  int ignored = (SetNonnullFrom(SetNull()), 5);
  return *global_ptr;
}

// The temporary bound to a reference lives on; the other one is destroyed at
// the end of the full expression.
int lifetime_extended_ok() {
  global_ptr = nullptr;
  const SetNull& kept = (SetNonnull(), SetNull());
  return *global_ptr;
}

int lifetime_extended_bad() {
  global_ptr = &storage;
  const SetNonnull& kept = (SetNull(), SetNonnull());
  return *global_ptr;
}

// No comma: an assignment evaluates its right operand first, so that operand's
// temporary is constructed first and destroyed last.
int assignment_ok() {
  global_ptr = &storage;
  SetNull().cell() = SetNonnull().value();
  return *global_ptr;
}

int assignment_bad() {
  global_ptr = &storage;
  SetNonnull().cell() = SetNull().value();
  return *global_ptr;
}

int compound_assignment_ok() {
  global_ptr = &storage;
  SetNull().cell() += SetNonnull().value();
  return *global_ptr;
}

int compound_assignment_bad() {
  global_ptr = &storage;
  SetNonnull().cell() += SetNull().value();
  return *global_ptr;
}

} // namespace comma_operator_value
