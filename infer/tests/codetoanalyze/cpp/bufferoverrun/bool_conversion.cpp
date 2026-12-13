/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A conversion to bool is the value of its operand in this analysis: a write
// by a destructor after the value is returned is taken into account as for
// that operand, including through aliased arguments.

namespace bool_conversion {

struct Counter {
  unsigned n;
  bool has() const { return n; }
};

struct WriteOnExit {
  Counter* to;
  ~WriteOnExit() { to->n = 5; }
};

static bool read_then_write(const Counter* read, Counter* write) {
  WriteOnExit guard{write};
  return read->n;
}

void destructor_aliased_arguments_Bad() {
  int array[5];
  Counter c{0};
  if (!read_then_write(&c, &c)) {
    array[c.n] = 0;
  }
}

void destructor_disjoint_arguments_Good() {
  int array[5];
  Counter c{1};
  Counter other{0};
  if (!read_then_write(&c, &other)) {
    array[other.n] = 0;
  }
}

static bool wrapper(Counter* c) { return read_then_write(c, c); }

void nested_destructor_aliased_arguments_Bad() {
  int array[5];
  Counter c{0};
  if (!wrapper(&c)) {
    array[c.n] = 0;
  }
}

void sequenced_may_alias_Bad(int choose) {
  int array[5];
  Counter c{0};
  Counter other{0};
  unsigned* target = choose ? &c.n : &other.n;
  if (read_then_write(&c, &other) != (*target = 5, 1)) {
    array[c.n] = 0;
  }
}

void getter_guard_Good(int x) {
  int array[5];
  Counter c;
  c.n = x ? 0 : 5;
  if (c.has()) {
    array[c.n - 1] = 0;
  }
}

void getter_guard_Bad(int x) {
  int array[5];
  Counter c;
  c.n = x ? 0 : 5;
  if (c.has()) {
    array[c.n] = 0;
  }
}

} // namespace bool_conversion
