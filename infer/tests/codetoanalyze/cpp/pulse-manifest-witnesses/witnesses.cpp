/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>

// An uninitialized read does not stop the path, so no disjunct is an error for it: the summary
// keeps a witness.
int uninit_read_bad() {
  int x;
  return x + 1;
}

// 32 paths reach the loop, and the loop head keeps 20 of them. The null dereference of the first
// iteration is reported, then its error disjunct is dropped at the full loop head: the summary
// keeps a witness.
int branches_then_loop_null_bad(int a, int b, int c, int d, int e, int n) {
  int x = 0;
  if (a) x += 1;
  if (b) x += 2;
  if (c) x += 4;
  if (d) x += 8;
  if (e) x += 16;
  for (int i = 0; i < n; i++) {
    if (i == 0) {
      int* p = nullptr;
      *p = x;
    }
  }
  return x;
}

bool is_one(int x) { return x == 1; }

void store_null_if_one(int x, int v) {
  int* q = nullptr;
  if (is_one(x)) {
    *q = v;
  }
}

// the same, with the latent issue of a callee that becomes manifest in the caller: the witness
// has the caller's state
int callee_null_after_cap_bad(int a, int b, int c, int d, int e, int n) {
  int x = 0;
  if (a) x += 1;
  if (b) x += 2;
  if (c) x += 4;
  if (d) x += 8;
  if (e) x += 16;
  for (int i = 0; i < n; i++) {
    if (i == 0) {
      store_null_if_one(1, x);
    }
  }
  return x;
}

// the first read is reached on three paths and the second read is another issue: one witness
// each
int uninit_twice_bad(int a, int b) {
  int x;
  int y = 0;
  if (a) {
    y = 1;
  } else if (b) {
    y = 2;
  }
  int r = x + y;
  int z;
  return r + z;
}

// the error disjunct is kept, so there is no witness
int few_paths_null_bad(int a) {
  int x = 0;
  if (a) x = 1;
  int* p = nullptr;
  *p = x;
  return x;
}

// one path reaches the loop, so the error disjunct fits at the loop head: no witness
int loop_null_few_paths_bad(int n) {
  int x = 0;
  for (int i = 0; i < n; i++) {
    if (i == 0) {
      int* p = nullptr;
      *p = x;
    }
  }
  return x;
}

// an empty optional accessed in a lambda is not reported, so it gets no witness, even though its
// error disjunct is dropped at the full loop head
int suppressed_optional_in_lambda_ok(int a, int b, int c, int d, int e, int n) {
  auto f = [=]() {
    int x = 0;
    if (a) x += 1;
    if (b) x += 2;
    if (c) x += 4;
    if (d) x += 8;
    if (e) x += 16;
    for (int i = 0; i < n; i++) {
      if (i == 0) {
        std::optional<int> o;
        x += o.value();
      }
    }
    return x;
  };
  return f();
}

struct Node {
  int data;
};

// the issue type is disabled by default, so the issue is not reported and gets no witness, even
// though its error disjunct is dropped at the full loop head
int compared_to_null_after_cap_ok(
    Node* q, int a, int b, int c, int d, int e, int n) {
  int x = 0;
  if (a) x += 1;
  if (b) x += 2;
  if (c) x += 4;
  if (d) x += 8;
  if (e) x += 16;
  for (int i = 0; i < n; i++) {
    if (i == 0) {
      if (q == nullptr) {
        x += q->data;
      }
    }
  }
  return x;
}

// the same, with a constant address that is not null
int constant_address_after_cap_ok(int a, int b, int c, int d, int e, int n) {
  int x = 0;
  if (a) x += 1;
  if (b) x += 2;
  if (c) x += 4;
  if (d) x += 8;
  if (e) x += 16;
  for (int i = 0; i < n; i++) {
    if (i == 0) {
      int* p = (int*)42;
      *p = x;
    }
  }
  return x;
}

// a latent issue is not manifest: no witness
int latent_param_null_ok(int x) {
  int* p = nullptr;
  if (is_one(x)) {
    return *p;
  }
  return 0;
}

// callers do not apply witnesses: the summary and the issues of this caller do not depend on them
int caller_of_witnessed_ok(int n) {
  return branches_then_loop_null_bad(0, 0, 0, 0, 0, n) + uninit_read_bad();
}
