/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A reference bound to an object with static storage duration can be read
// inside a lambda without being captured: the read is not an odr-use, so only
// the lambda body names the enclosing variable. As for a const local, the
// initialisation of such a reference is not reported when a closure reads it.

namespace lambda_reference {

struct Table {
  static const int kRow[2];
  static int mutableRow[2];
};
const int Table::kRow[2] = {1, 2};
int Table::mutableRow[2] = {3, 4};

void use(int);
int get();

void reference_to_static_read_in_lambda_ok(int i) {
  const int (&row)[2] = Table::kRow;
  auto f = [&]() { use(row[i & 1]); };
  f();
}

// The referent does not need to be const.
void reference_to_mutable_static_read_in_lambda_ok(int i) {
  int (&row)[2] = Table::mutableRow;
  auto f = [&]() { use(row[i & 1]); };
  f();
}

void rvalue_reference_to_static_read_in_lambda_ok() {
  int&& value = static_cast<int&&>(Table::mutableRow[0]);
  auto f = [&]() { use(value); };
  f();
}

template <class T>
void reference_to_static_read_in_generic_lambda_ok(int i) {
  const auto& row = T::kRow;
  auto f = [&](auto x) { use(row[i & 1] + static_cast<int>(x)); };
  f(1);
  f(2.0);
}

void call_generic(int i) {
  reference_to_static_read_in_generic_lambda_ok<Table>(i);
}

// A reference to a local is odr-used, so the lambda captures it.
void reference_to_local_read_in_lambda_ok(int i) {
  const int local[2] = {i, i + 1};
  const int (&row)[2] = local;
  auto f = [&]() { use(row[i & 1]); };
  f();
}

// A const integer that a lambda reads without capturing it is not reported.
void const_int_read_in_lambda_ok() {
  const int n = 7;
  auto f = [&]() { use(n); };
  f();
}

// TRUE POSITIVE: a value that is never read.
void dead_store_bad() { int x = get(); }

// TRUE POSITIVE: the first value is overwritten before the capture.
void overwritten_before_generic_lambda_bad() {
  int x = get();
  x = get();
  auto f = [x](auto y) { use(x + static_cast<int>(y)); };
  f(1);
  f(2.0);
}

// TRUE POSITIVE: the lambda reads something else.
void reference_to_static_not_read_by_lambda_bad(int i) {
  const int (&row)[2] = Table::kRow;
  auto f = [&]() { use(i); };
  f();
}

// TRUE POSITIVE: the lambda reads its own variable of the same name.
void reference_shadowed_in_lambda_bad(int i) {
  const int (&row)[2] = Table::kRow;
  auto f = [&]() {
    int (&row)[2] = Table::mutableRow;
    use(row[i & 1]);
  };
  f();
}

// TRUE POSITIVE: a reference bound on every iteration and never read.
void reference_in_loop_not_read_by_lambda_bad(int n) {
  for (int k = 0; k < n; k++) {
    const int (&row)[2] = Table::kRow;
    auto f = [&]() { use(k); };
    f();
  }
}

// TRUE POSITIVE: of two same-named references, a lambda reads only the first.
void same_name_references_in_sibling_blocks_bad(int i, bool b) {
  if (b) {
    const int (&row)[2] = Table::kRow;
    auto f = [&]() { use(row[i & 1]); };
    f();
  } else {
    const int (&row)[2] = Table::kRow;
  }
}

// TRUE POSITIVE: declared by one file included twice, the references get the
// same name, and a name that two locals share is not exempted.
void references_named_alike_by_includes_bad(int i, bool b) {
  if (b) {
#include "dead_stores_lambda_reference_row.inc"
    auto f = [&]() { use(row[i & 1]); };
    f();
  } else {
#include "dead_stores_lambda_reference_row.inc"
  }
}

// A lambda nested in another lambda reads the reference.
void reference_read_in_nested_lambda_ok(int i) {
  const int (&row)[2] = Table::kRow;
  auto outer = [&]() {
    auto inner = [&]() { use(row[i & 1]); };
    inner();
  };
  outer();
}

// KNOWN LIMITATION: as for a capture, the read counts although the lambda is
// never called.
void FN_reference_read_by_uncalled_lambda_bad() {
  int (&row)[2] = Table::mutableRow;
  auto f = [&]() { use(row[0]); };
  (void)f;
}

// KNOWN LIMITATION: as for a capture, a read on a path that never runs counts.
void FN_reference_read_in_dead_branch_of_lambda_bad() {
  const int (&row)[2] = Table::kRow;
  auto f = [&]() {
    if (false) {
      use(row[0]);
    }
  };
  f();
}

// KNOWN LIMITATION: as for const locals, a variable is identified by its name
// and declaration position. One macro expansion gives the dead reference of
// the middle lambda the position of the outer reference, which the inner
// lambda reads, so the dead store in the middle lambda is not reported.
#define ROW_READ_BY_NESTED_LAMBDA        \
  int (&row)[2] = Table::mutableRow;     \
  auto middle = []() {                   \
    {                                    \
      int (&row)[2] = Table::mutableRow; \
    }                                    \
    auto inner = []() { use(row[0]); };  \
    inner();                             \
  };                                     \
  middle();                              \
  use(row[1]);

void FN_dead_reference_named_like_outer_in_macro_bad() {
  ROW_READ_BY_NESTED_LAMBDA
}

#undef ROW_READ_BY_NESTED_LAMBDA

// The last tests renumber lines with #line, so they stay at the end.

// TRUE POSITIVE: #line gives the two references the same name.
void references_named_alike_by_line_directive_bad(int i, bool b) {
  if (b) {
#line 1000
    const int (&row)[2] = Table::kRow;
    auto f = [&]() { use(row[i & 1]); };
    f();
  } else {
#line 1000
    const int (&row)[2] = Table::kRow;
  }
}

// TRUE POSITIVE: the first value written to the int is never read; the
// reference that has the same name does not exempt it.
void reference_and_int_named_alike_bad(bool b) {
  if (b) {
#line 2000
    int (&row)[2] = Table::mutableRow;
    auto f = [&]() { use(row[0]); };
    f();
  } else {
#line 2000
    int row = get();
    row = get();
    use(row);
  }
}

// TRUE POSITIVE: #line gives the init-capture of a nested lambda the name of
// the unused reference; the init-capture belongs to the lambda that creates the
// nested one, so it is no read of the reference.
// clang-format off
void reference_named_like_nested_init_capture_bad() {
#line 3000
  int (&row)[2] = Table::mutableRow;
#line 3010
  auto outer = []() {
    auto inner = [
#line 3000
  row = get()]() { use(row); };
    inner();
  };
  outer();
}
// clang-format on

// KNOWN LIMITATION: the same as the macro case above, through #line.
// clang-format off
void FN_dead_reference_named_like_outer_by_line_directive_bad() {
#line 4000
  int (&row)[2] = Table::mutableRow;
#line 4010
  auto middle = []() {
    {
#line 4000
  int (&row)[2] = Table::mutableRow;
#line 4020
    }
    auto inner = []() { use(row[0]); };
    inner();
  };
  middle();
  use(row[1]);
}
// clang-format on

} // namespace lambda_reference
