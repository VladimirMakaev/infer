/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A reference bound to an object with static storage duration can be read inside a lambda
// without being captured: the read is not an odr-use, so the lambda body names the enclosing
// variable directly and the enclosing procedure sees no read of it. The exemption for const
// locals read by a closure checks the const qualifier of the local itself, which a reference
// never has (the const belongs to the referent), so these stores are still reported.

namespace lambda_reference {

struct Table {
  static const int kRow[2];
  static int mutableRow[2];
};
const int Table::kRow[2] = {1, 2};
int Table::mutableRow[2] = {3, 4};

void use(int);
int get();

// KNOWN LIMITATION: the lambda reads the reference without capturing it.
void FP_reference_to_static_read_in_lambda_ok(int i) {
  const int (&row)[2] = Table::kRow;
  auto f = [&]() { use(row[i & 1]); };
  f();
}

// KNOWN LIMITATION: the same when the referent is not const.
void FP_reference_to_mutable_static_read_in_lambda_ok(int i) {
  int (&row)[2] = Table::mutableRow;
  auto f = [&]() { use(row[i & 1]); };
  f();
}

// KNOWN LIMITATION: the same through a generic lambda called at two argument types.
template <class T>
void FP_reference_to_static_read_in_generic_lambda_ok(int i) {
  const auto& row = T::kRow;
  auto f = [&](auto x) { use(row[i & 1] + static_cast<int>(x)); };
  f(1);
  f(2.0);
}

void call_generic(int i) { FP_reference_to_static_read_in_generic_lambda_ok<Table>(i); }

// A reference to a local is odr-used, so the lambda captures it and the read is seen.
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

} // namespace lambda_reference
