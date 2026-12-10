/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A function-local static's initialiser is not translated, because it runs
// once and translating it at the declaration would claim it runs every time.
// The locals it reads are still read, so their stores are not dead.

struct D {
  int x;
};
const D& make();
int use(int);
int use2(int, int);
const D* build();

const D& static_lambda_init_ok() {
  const auto create = []() -> const D& { return make(); };
  static const D& my = create();
  return my;
}

int static_int_init_ok(int a) {
  const int k = a + 1;
  static const int s = use(k);
  return s;
}

int static_in_nested_block_ok(int a) {
  const int k = a + 1;
  if (a > 0) {
    static const int s = use(k);
    return s;
  }
  return 0;
}

int thread_local_init_ok(int a) {
  const int k = a + 1;
  thread_local const int s = use(k);
  return s;
}

int static_from_two_locals_ok(int a) {
  const int p = a + 1;
  const int q = a + 2;
  static const int s = use2(p, q);
  return s;
}

// the static's initialiser decides it one variable at a time: `used` is read
// by it and is not dead, `unused` is read by nothing and is
int static_from_other_local_bad(int a) {
  const int used = a + 1;
  int unused = a + 2;
  static const int s = use(used);
  return s;
}

// a static in the function does not keep an unrelated local alive
int dead_despite_static_bad() {
  int k = 1;
  static int s = 0;
  return s;
}

// the initialiser reads no local, so there is nothing to keep alive
int static_no_local_read_bad(int a) {
  int k = a + 1;
  static const int s = use(7);
  return s;
}

// the initialiser is an immediately invoked lambda whose locals belong to the
// lambda, not here: nothing in this frame is read, and nothing in this frame
// may be named by what the declaration emits
const D* iife_static_ok() {
  static const D* const cached = []() {
    D local{};
    int tmp = local.x + 1;
    return build();
  }();
  return cached;
}

// a local only copied by a lambda in the initialiser is read when the closure
// is built
int lambda_capture_in_static_init_ok(int a) {
  const int k = a + 1;
  static const int s = [k]() { return k; }();
  return s;
}

// the same for a default capture by value and for an init-capture that copies
// the local
int lambda_default_copy_capture_in_static_init_ok(int a) {
  int q = a + 2;
  static const int s = [=]() { return q; }();
  return s;
}

int lambda_init_capture_copy_in_static_init_ok(int a) {
  int k = a + 1;
  static const int s = [v = k]() { return v; }();
  return s;
}

// a parameter is copied like a local
int assigned_parameter_captured_ok(int x) {
  x = use(x);
  static int s = [x]() { return x; }();
  return s;
}

// the copy reads the value the local holds when the closure is built: a store
// overwritten before that is still dead
int lambda_capture_of_overwritten_local_bad(int a) {
  int k = a + 1;
  k = a + 2;
  static const int s = [k]() { return k; }();
  return s;
}

// a copy keeps the copied local alive, not its neighbours
int lambda_capture_beside_dead_local_bad(int a) {
  int unused = a * 5;
  int k = a + 1;
  static const int s = [k]() { return k; }();
  return s;
}

// a lambda that is never constructed copies nothing
int never_constructed_copy_capture_bad(int a) {
  int x = a + 1;
  static int saved = false ? [x]() { return x; }() : use(a);
  return saved;
}

// a lambda that assigns the local by reference may run before the copy is
// built, so the copy does not count
int reference_write_before_copy_bad(int a) {
  int x = a + 1;
  static int saved = ([&x]() { x = 42; }(), [x]() { return x; }());
  return saved;
}

// an init-capture that takes the local's address copies nothing from it
int address_init_capture_bad(int a) {
  int x = a + 1;
  static int saved = [p = &x]() {
    *p = 42;
    return *p;
  }();
  return saved;
}

// captures by reference are left as before: these overwrite the incoming value
// before reading it
int lambda_capture_by_reference_write_only_bad(int a) {
  int x = a + 1;
  static int saved = [&x]() {
    x = 42;
    return x;
  }();
  return saved;
}

int lambda_init_capture_reference_write_only_bad(int a) {
  int x = a + 1;
  static const bool done = [&r = x]() {
    r = 42;
    return true;
  }();
  return done ? 1 : 0;
}

// The initialiser runs on the first pass only. A declaration that one call can
// pass twice reads nothing, as before: the store after it in the loop is dead
// and reported, and so is the store before the loop, falsely, since the first
// iteration copies it.
int static_in_loop_captures_by_value_bad(int a) {
  int x = a + 1;
  int sum = 0;
  for (int i = 0; i < 2; ++i) {
    static int saved = [x]() { return x; }();
    x = a + 2;
    sum += saved;
  }
  return sum;
}

// a declaration outside any loop reads whatever one in a loop does: the store
// before the branch is copied by the first, the store in the loop by neither
int static_in_branch_and_loop_bad(int a, bool flag) {
  int x = a + 1;
  if (flag) {
    static int other = [x]() { return x; }();
    return other;
  }
  for (int i = 0; i < 2; ++i) {
    static int saved = [x]() { return x; }();
    x = a + 2;
    use(saved);
  }
  return use(a);
}

// left as before: a capture by reference, a lambda constructed on one branch
// only, and an init-capture that computes from the local all read it, and the
// store is still reported
int FP_lambda_capture_by_reference_in_static_init_ok(int a) {
  int k = a + 1;
  static const int s = [&k]() { return k; }();
  return s;
}

int FP_lambda_capture_on_one_branch_ok(bool flag, int a) {
  int x;
  if (flag) {
    x = a;
  }
  static int saved = flag ? [x]() { return x; }() : 0;
  return saved;
}

int FP_lambda_init_capture_expression_ok(int a) {
  const int k = a + 1;
  static const int s = [v = k * 2]() { return v; }();
  return s;
}

int ordinary_init_ok(int a) {
  const int k = a + 1;
  const int s = use(k);
  return s;
}

int static_constexpr_ok(int a) {
  constexpr int k = 41;
  static constexpr int s = k + 1;
  return s + a;
}

int real_dead_bad(int a) {
  int k = a + 1;
  k = 3;
  return use(0);
}
