/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A loop with a constant bound that the iteration bound cuts before any state leaves it goes on for
// a bounded number of extra iterations, executed like any other: stores through references that a
// call returns land where the call says. Only the normal exits of the loop are taken: an exception
// thrown in an extra iteration ends that path. See also c/pulse/constant_table_loop_exit.c.

#include <string>

namespace loop_exit_continuation {

void tick();

struct Components {
  int slots[20];
};

int& component(int /*unused*/, Components& components, int i) {
  return components.slots[i];
}

int read_after_store_through_returned_reference_ok() {
  Components c;
  for (int i = 0; i < 20; ++i) {
    component(0, c, i) = 5;
  }
  return c.slots[19];
}

struct Fields {
  int a;
  int b;
  Fields() {}
};

int& second_field(int /*unused*/, Fields& fields) { return fields.b; }

struct FieldProxy {
  int initialized;
  int& field(Fields& fields) { return fields.b; }
};

int read_after_last_iteration_store_through_argument_ok() {
  Fields fields;
  for (int i = 0; i < 20; ++i) {
    if (i == 19) {
      second_field(0, fields) = 5;
    }
  }
  return fields.b;
}

int read_after_last_iteration_store_through_member_ok() {
  Fields fields;
  FieldProxy proxy{0};
  for (int i = 0; i < 20; ++i) {
    if (i == 19) {
      proxy.field(fields) = 5;
    }
  }
  return fields.b;
}

int read_unwritten_field_after_loop_bad() {
  Fields fields;
  FieldProxy proxy{0};
  for (int i = 0; i < 20; ++i) {
    proxy.field(fields) = i;
  }
  return fields.a;
}

void null_after_loop_that_throws_ok() {
  try {
    for (int i = 0; i < 20; ++i) {
      tick();
      if (i == 10) {
        throw 1;
      }
    }
    int* p = nullptr;
    *p = 1;
  } catch (int) {
  }
}

void FN_null_in_handler_after_late_throw_bad() {
  try {
    for (int i = 0; i < 20; ++i) {
      tick();
      if (i == 10) {
        throw 1;
      }
    }
  } catch (int) {
    int* p = nullptr;
    *p = 1;
  }
}

// The extra paths decide no other report: a copy that only they modify is reported on as without
// them. Here the many paths of the first branch fill the disjunct limit before the loop.

struct Object {
  std::string data;
  const std::string& value() const { return data; }
};

const Object& input();

int output(const std::string&);

int count_flags(int a, int b, int c, int d, int e, int f) {
  int r = 0;
  if (a) {
    r += 1;
  }
  if (b) {
    r += 2;
  }
  if (c) {
    r += 4;
  }
  if (d) {
    r += 8;
  }
  if (e) {
    r += 16;
  }
  if (f) {
    r += 32;
  }
  return r;
}

int copy_modified_after_loop_ok(int mode, int a, int b, int c, int d, int e, int f) {
  if (mode < 0) {
    return count_flags(a, b, c, d, e, f);
  }
  std::string copy = input().value();
  if (mode == 1) {
    for (int i = 0; i < 20; ++i) {
      tick();
    }
    copy = "different";
  }
  return output(copy);
}

int copy_field_modified_after_loop_ok(int mode, int a, int b, int c, int d, int e, int f) {
  if (mode < 0) {
    return count_flags(a, b, c, d, e, f);
  }
  Object copy = input();
  if (mode == 1) {
    for (int i = 0; i < 20; ++i) {
      tick();
    }
    copy.data = "different";
  }
  return output(copy.data);
}

int copy_never_modified_bad() {
  std::string copy = input().value();
  return output(copy);
}

} // namespace loop_exit_continuation
