/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
namespace unknown_call_answer_latent {

struct Obj {
  int f;
};

Obj global_obj;
int null_count;

// Declared only. Each test uses its own functions: Pulse takes two calls of the same unknown
// function with the same arguments to return the same value.
int unknown_a();
int unknown_b(int x);
int unknown_c();
int unknown_d(int x);
int unknown_e(int x);
int unknown_other();
int unknown_g(int x);
void unknown_effect(int x);

// A callee answers with the result of an unknown call.
bool has_a() { return unknown_a() != 0; }
bool has_b(int x) { return unknown_b(x) != 0; }
bool has_c() { return unknown_c() != 0; }
bool has_d(int x) { return unknown_d(x) != 0; }
bool has_e(int x) { return unknown_e(x) != 0; }

// The callers of this function cannot change the answer: the null dereference is manifest.
int no_arg_answer_bad() {
  Obj* p = nullptr;
  if (has_a()) {
    p = &global_obj;
  }
  return p->f;
}

// The answer depends on [x]: latent.
int arg_answer_latent_ok(int x) {
  Obj* p = nullptr;
  if (has_b(x)) {
    p = &global_obj;
  }
  return p->f;
}

// An unrelated test of [q] beforehand changes nothing.
int no_arg_answer_after_test_bad(Obj* q) {
  if (q == nullptr) {
    null_count++;
  }
  Obj* p = nullptr;
  if (has_c()) {
    p = &global_obj;
  }
  return p->f;
}

// Where [q] is null, [q], [p] and the answer were all equal to 0 and the two tests became one
// condition, as manifest as the test of [q]. Still latent.
int arg_answer_after_test_latent_ok(int x, Obj* q) {
  if (q == nullptr) {
    null_count++;
  }
  Obj* p = nullptr;
  if (has_d(x)) {
    p = &global_obj;
  }
  return p->f;
}

// Same when the earlier test is about another unknown result.
int arg_answer_after_unknown_test_latent_ok(int x) {
  if (unknown_other() == 0) {
    null_count++;
  }
  Obj* p = nullptr;
  if (has_e(x)) {
    p = &global_obj;
  }
  return p->f;
}

Obj* null_after_effect(int x) {
  unknown_effect(x);
  return nullptr;
}

// The callee always returns null.
int null_callee_after_test_bad(int x, Obj* q) {
  if (q == nullptr) {
    null_count++;
  }
  return null_after_effect(x)->f;
}

Obj* pick(bool use_null) {
  if (use_null) {
    return nullptr;
  }
  return &global_obj;
}

// The caller forces the callee to return null.
int forced_null_after_test_bad(Obj* q) {
  if (q == nullptr) {
    null_count++;
  }
  return pick(true)->f;
}

// The caller tests the unknown result itself.
int caller_test_after_test_bad(int x, Obj* q) {
  if (q == nullptr) {
    null_count++;
  }
  Obj* p = nullptr;
  if (unknown_g(x) != 0) {
    p = &global_obj;
  }
  return p->f;
}

} // namespace unknown_call_answer_latent
