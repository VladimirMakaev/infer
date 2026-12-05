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
  int tag;
  double number;
  long integer;

  // A tagged number that converts its integer payload when read.
  const double& get() const {
    return (tag == 1 && (const_cast<Tagged*>(this)->tag = 0,
                         const_cast<Tagged*>(this)->number = integer),
            number);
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

} // namespace comma_operator_value
