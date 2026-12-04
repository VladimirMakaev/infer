/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// Assigning a struct returned by a call to a variable that already exists.

struct result {
  unsigned char code;
  unsigned char step;
  unsigned short detail;
};

struct result result_unknown(int rc);

struct result result_full(int rc) {
  struct result r = {(unsigned char)rc, 2, 3};
  return r;
}

struct result result_wrapper(int rc) { return result_unknown(rc); }

int assign_from_defined_call_ok(int rc) {
  struct result r;
  r = result_full(rc);
  return r.code + r.step + r.detail;
}

int assign_from_unknown_call_ok(int rc) {
  struct result r;
  r = result_unknown(rc);
  return r.code + r.detail;
}

int assign_from_wrapper_in_branch_ok(int rc) {
  struct result r;
  if (rc > 0) {
    r = result_wrapper(rc);
  } else {
    r = result_full(rc);
  }
  return r.code;
}

struct holder {
  int tag;
  struct result last;
};

int assign_to_field_ok(struct holder* h, int rc) {
  h->last = result_full(rc);
  return h->last.detail;
}

int assign_through_pointer_ok(struct result* out, int rc) {
  *out = result_full(rc);
  return out->step;
}

int assign_copies_value_ok(void) {
  struct result r;
  r = result_full(1);
  if (r.code != 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int assign_copies_value_bad(void) {
  struct result r;
  r = result_full(1);
  if (r.code == 1 && r.detail == 3) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int assign_keeps_other_fields_bad(void) {
  struct holder h;
  h.last = result_full(1);
  return h.tag;
}

// The value of an assignment expression is the value assigned.
struct pointer_result {
  int code;
  int* ptr;
};

struct pointer_result pointer_result_null(void) {
  struct pointer_result r = {1, NULL};
  return r;
}

int assignment_expression_value_ok(void) {
  struct pointer_result r;
  if ((r = pointer_result_null()).code != 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int assignment_expression_value_bad(void) {
  struct pointer_result r;
  return *(r = pointer_result_null()).ptr;
}

// A member the callee leaves unset is reported where the callee reads it to return the struct;
// the member it sets is copied as initialized.
struct pointer_result pointer_result_partial(void) {
  struct pointer_result r;
  r.code = 1;
  return r;
}

int returned_initialized_member_ok(void) {
  struct pointer_result r;
  r = pointer_result_partial();
  return r.code;
}

// The value of an assignment is the value assigned, even if the destination changes before it is
// used.
static int cell = 7;

struct pointer_result pointer_result_cell(void) {
  struct pointer_result r = {2, &cell};
  return r;
}

static int point_to_cell(struct pointer_result* r) {
  r->ptr = &cell;
  return 0;
}

static int point_to_null(struct pointer_result* r) {
  r->ptr = NULL;
  return 0;
}

static int read_through(struct pointer_result r, int n) { return *r.ptr + n; }

int assignment_value_before_change_bad(void) {
  struct pointer_result r;
  return read_through(r = pointer_result_null(), point_to_cell(&r));
}

int assignment_value_before_change_ok(void) {
  struct pointer_result r;
  return read_through(r = pointer_result_cell(), point_to_null(&r));
}

// The unset member is reported where the callee reads it to return the struct, not where the
// caller later reads it.
int FN_read_returned_unset_member_bad(void) {
  struct pointer_result r;
  r = pointer_result_partial();
  return *r.ptr;
}
