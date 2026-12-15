/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// the calls whose int, long or long long reference result is read at once are flagged
// read_by_value

const int& pick_int(const int& a, const int& b);
const long& pick_long(const long& a, const long& b);
const long long& pick_long_long(const long long& a, const long long& b);
const unsigned& pick_unsigned(const unsigned& a, const unsigned& b);
int&& move_int(int& a);
volatile int& pick_volatile(volatile int& a);

enum class Level { Low, High };
const Level& pick_level(const Level& a, const Level& b);

struct Holder {
  const int& get() const;
};

int read_int(int a, int b) { return pick_int(a, b); }

long read_long_in_parentheses(long a, long b) {
  long r = (pick_long(a, b));
  return r;
}

long long read_long_long(long long a, long long b) { return pick_long_long(a, b) + 1; }

int read_xvalue(int a) { return move_int(a); }

// only the outer call is read at once
int read_outer_call(int a, int b) { return pick_int(pick_int(a, b), b); }

int address_of_result(int a, int b) {
  const int* p = &pick_int(a, b);
  return *p;
}

int reference_to_result(int a, int b) {
  const int& r = pick_int(a, b);
  return r;
}

unsigned read_unsigned(unsigned a, unsigned b) { return pick_unsigned(a, b); }

Level read_enum(Level a, Level b) { return pick_level(a, b); }

int read_volatile(volatile int& a) { return pick_volatile(a); }

int read_member_call(const Holder& h) { return h.get(); }

// the integer literal arguments of a call read at once are recorded, literal_args
int read_literal_arguments(int a) { return pick_int(-1, 10) + pick_int(a, (2)); }

long long read_long_long_literal(long long a) { return pick_long_long(a, -9000000000LL); }

// a literal under a conversion is not recorded
long read_converted_literal(long a) { return pick_long(a, 0); }

int read_cast_literal(int a) { return pick_int(a, (int)(bool)2); }

// nor is a literal argument of a call not read at once
int literal_address(int a) { return *&pick_int(a, 1); }
