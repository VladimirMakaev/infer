/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee pre/post that reads ONE caller object through TWO pre paths cannot be applied as it
// is: the summary must be specialized for the alias. Today the alias specialization is requested
// only when NO pre/post of the callee applies, so when another pre/post applies the one that reads
// both paths is lost.
//
// Every callee below has a pre/post that returns null and one that returns p. Neither keeps a
// condition: the flag tested is the result of a call with no body and does not escape, so the
// summary drops the test. A null dereference of the result is therefore manifest in a caller.

namespace two_pre_paths {

bool unknown_flag();

struct Cell {
  int v;
};

// The null pre/post reads a->v and b->v; the other one reads nothing.
int* read_two_or_null(const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = a->v + b->v;
    return nullptr;
  }
  return p;
}

// FN: one object passed twice. The "return p" pre/post applies, so no alias specialization is
// requested and the null pre/post is lost.
void FN_same_object_twice_bad(const Cell* c, int* p) {
  int* r = read_two_or_null(c, c, p);
  *r = 1;
}

// Control: two distinct objects need no alias.
void two_objects_bad(const Cell* c, const Cell* d, int* p) {
  int* r = read_two_or_null(c, d, p);
  *r = 1;
}

// Control: one object passed twice, but the callee reads it through ONE path.
int* read_one_or_null(const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = a->v;
    return nullptr;
  }
  return p;
}

void same_object_one_path_bad(const Cell* c, int* p) {
  int* r = read_one_or_null(c, c, p);
  *r = 1;
}

// Control: EVERY pre/post reads both paths, so none applies, the alias specialization is
// requested and the null return is found.
int* read_two_always(const Cell* a, const Cell* b, int* p) {
  *p = a->v + b->v;
  if (unknown_flag()) {
    return nullptr;
  }
  return p;
}

void same_object_all_paths_bad(const Cell* c, int* p) {
  int* r = read_two_always(c, c, p);
  *r = 1;
}

// No null return on any path.
int* read_two_nonnull(const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = a->v + b->v;
  }
  return p;
}

void same_object_twice_ok(const Cell* c, int* p) {
  int* r = read_two_nonnull(c, c, p);
  *r = 1;
}

// The same object reached through two fields of an aggregate.
struct Two {
  const Cell* a;
  const Cell* b;
};

int* read_fields_or_null(const Two& t, int* p) {
  if (unknown_flag()) {
    *p = t.a->v + t.b->v;
    return nullptr;
  }
  return p;
}

// FN: as FN_same_object_twice_bad, through t.a and t.b.
void FN_same_object_two_fields_bad(const Cell* c, int* p) {
  const Two t{c, c};
  int* r = read_fields_or_null(t, p);
  *r = 1;
}

void two_objects_two_fields_bad(const Cell* c, const Cell* d, int* p) {
  const Two t{c, d};
  int* r = read_fields_or_null(t, p);
  *r = 1;
}

// FN: the same object reached through a lambda's own capture and through a captured closure.
void FN_lambda_two_captures_bad(const Cell& c, int* p) {
  auto get = [&]() { return c.v; };
  auto run = [&]() -> int* {
    if (unknown_flag()) {
      *p = c.v + get();
      return nullptr;
    }
    return p;
  };
  int* r = run();
  *r = 1;
}

// Control: the lambda reads the object through its own capture only.
void lambda_one_capture_bad(const Cell& c, int* p) {
  auto run = [&]() -> int* {
    if (unknown_flag()) {
      *p = c.v + c.v;
      return nullptr;
    }
    return p;
  };
  int* r = run();
  *r = 1;
}

// The same slot read through arr[i] and arr[j] with i == j in the caller.
int* read_idx_or_null(const Cell* const* arr, int i, int j, int* p) {
  if (unknown_flag()) {
    *p = arr[i]->v + arr[j]->v;
    return nullptr;
  }
  return p;
}

// FN: the two paths meet below an array index, which an alias specialization cannot express, so
// the null pre/post is lost even if the specialization is requested.
void FN_same_slot_two_indices_bad(const Cell* const* arr, int i, int* p) {
  int* r = read_idx_or_null(arr, i, i, p);
  *r = 1;
}

void two_slots_bad(const Cell* const* arr, int i, int j, int* p) {
  int* r = read_idx_or_null(arr, i, j, p);
  *r = 1;
}

} // namespace two_pre_paths
