/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

/* A struct-valued call assigned to an existing object writes the fields of that
   object for every form of left-hand side, whether the callee is defined here
   or only declared. Each _ok reads a field the callee wrote. */
struct call_result {
  int x, y;
};

static struct call_result make_result(void) {
  return (struct call_result){1, 42};
}

struct call_result declared_only_result(void);

struct result_holder {
  struct call_result r;
  int z;
};

/* *out */
static bool fill(struct call_result* out) {
  *out = make_result();
  return out->x == 1;
}

int assign_call_through_pointer_ok(void) {
  struct call_result c;
  if (!fill(&c)) {
    return 0;
  }
  return c.y;
}

static bool fill_declared_only(struct call_result* out) {
  *out = declared_only_result();
  return out->x == 1;
}

int assign_declared_only_call_through_pointer_ok(void) {
  struct call_result c;
  if (!fill_declared_only(&c)) {
    return 0;
  }
  return c.y;
}

/* out->r */
static void set_member(struct result_holder* out) { out->r = make_result(); }

int assign_call_to_member_through_pointer_ok(void) {
  struct result_holder h;
  h.z = 0;
  set_member(&h);
  return h.r.y + h.z;
}

static void set_member_declared_only(struct result_holder* out) {
  out->r = declared_only_result();
}

int assign_declared_only_call_to_member_through_pointer_ok(void) {
  struct result_holder h;
  h.z = 0;
  set_member_declared_only(&h);
  return h.r.y + h.z;
}

/* out[i]: the initialization of array elements is not tracked, so the value the
   callee wrote is checked; a declared-only callee may replace a known value */
static void set_element(struct call_result* out, int i) {
  out[i] = make_result();
}

int assign_call_to_element_through_pointer_ok(void) {
  struct call_result a[2];
  set_element(a, 1);
  if (a[1].y != 42) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

static void set_element_declared_only(struct call_result* out, int i) {
  out[i] = declared_only_result();
}

int assign_declared_only_call_to_element_through_pointer_ok(void) {
  struct call_result a[2];
  set_element_declared_only(a, 1);
  return a[1].y;
}

int assign_declared_only_call_to_element_through_pointer_bad(void) {
  struct call_result a[2] = {{1, 2}, {3, 4}};
  set_element_declared_only(a, 1);
  if (a[1].y != 4) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* h.r */
int assign_call_to_member_ok(void) {
  struct result_holder h;
  h.z = 0;
  h.r = make_result();
  return h.r.y + h.z;
}

int assign_declared_only_call_to_member_ok(void) {
  struct result_holder h;
  h.z = 0;
  h.r = declared_only_result();
  return h.r.y + h.z;
}

/* a[i], as out[i] */
int assign_call_to_element_ok(void) {
  struct call_result a[2];
  a[0] = make_result();
  if (a[0].y != 42) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assign_declared_only_call_to_element_ok(void) {
  struct call_result a[2];
  a[0] = declared_only_result();
  return a[0].y;
}

int assign_declared_only_call_to_element_bad(void) {
  struct call_result a[2] = {{1, 2}, {3, 4}};
  a[0] = declared_only_result();
  if (a[0].y != 2) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* **pp */
static void set_through_double_pointer(struct call_result** pp) {
  **pp = make_result();
}

int assign_call_through_double_pointer_ok(void) {
  struct call_result c;
  struct call_result* p = &c;
  set_through_double_pointer(&p);
  return c.y;
}

static void set_through_double_pointer_declared_only(struct call_result** pp) {
  **pp = declared_only_result();
}

int assign_declared_only_call_through_double_pointer_ok(void) {
  struct call_result c;
  struct call_result* p = &c;
  set_through_double_pointer_declared_only(&p);
  return c.y;
}

/* c, a local variable */
int assign_call_to_local_ok(void) {
  struct call_result c;
  c = make_result();
  return c.y;
}

int assign_declared_only_call_to_local_ok(void) {
  struct call_result c;
  c = declared_only_result();
  return c.y;
}

/* the copied values are the callee's */
int assign_call_through_pointer_value_bad(void) {
  struct call_result c;
  fill(&c);
  if (c.y == 42) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* only the fields of the destination are written */
int assign_call_to_member_other_field_bad(void) {
  struct result_holder h;
  h.r = make_result();
  return h.z;
}

int assign_call_to_member_through_pointer_other_field_bad(void) {
  struct result_holder h;
  set_member(&h);
  return h.z;
}

/* a small struct returned by either of two calls, then copied out */
typedef struct {
  unsigned char code, stage;
  unsigned short detail;
} status_t;

static status_t make_status(unsigned char code, unsigned short detail) {
  status_t s = {.code = code, .stage = 0xff, .detail = detail};
  return s;
}

static status_t check_status(int a) {
  if (a) {
    return make_status(1, 2);
  }
  return make_status(0, 0);
}

void copy_out_assigned_status_ok(int a, status_t* out) {
  status_t s;
  s = check_status(a);
  if (s.code != 0 && s.code != 3) {
    *out = s;
  }
}

/* The callee builds its result while it reads the left-hand side through a
   pointer: the result is only written into the left-hand side once the call has
   returned. */
static struct call_result rotate(const struct call_result* v) {
  return (struct call_result){-v->y, v->x};
}

int assign_call_reading_lhs_through_pointer_ok(void) {
  struct call_result v = {1, 2};
  v = rotate(&v);
  if (v.y == -2) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assign_call_reading_lhs_through_pointer_bad(void) {
  struct call_result v = {1, 2};
  v = rotate(&v);
  if (v.y == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* The value of the assignment is the assigned value, also when another argument
   changes the left-hand side before the call. */
static int overwrite_x(struct call_result* p) {
  p->x = 7;
  return 0;
}

static int read_x(struct call_result arg, int unused) { return arg.x + unused; }

int assignment_value_as_argument_bad(void) {
  struct call_result c = {0, 0};
  if (read_x(c = make_result(), overwrite_x(&c)) == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assignment_value_as_argument_ok(void) {
  struct call_result c = {0, 0};
  if (read_x(c = make_result(), overwrite_x(&c)) == 7) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assigned_copy_as_argument_bad(void) {
  struct call_result c = {0, 0};
  struct call_result value = make_result();
  c = value;
  if (read_x(value, overwrite_x(&c)) == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* the result is written through the left-hand side, also when the callee is
   only declared */
int assign_call_through_null_bad(void) {
  struct call_result* p = NULL;
  *p = make_result();
  return 0;
}

int assign_declared_only_call_through_null_bad(void) {
  struct call_result* p = NULL;
  *p = declared_only_result();
  return 0;
}

/* An array too long to copy element by element is copied as one value, which
   writes none of its elements: when they can hold pointers, the struct is
   stored as a whole instead, so what they point to stays reachable from the
   left-hand side. */
struct pointer_table {
  int* items[17];
};

static struct pointer_table make_pointer_table(void) {
  return (struct pointer_table){.items = {[0] = malloc(sizeof(int))}};
}

struct pointer_table saved_pointer_table;

void assign_call_with_pointer_array_to_global_ok(void) {
  saved_pointer_table = make_pointer_table();
}

void assign_call_with_pointer_array_to_local_leak_bad(void) {
  struct pointer_table table;
  table = make_pointer_table();
}

/* so can integers wider than a short, as a pointer converted to uintptr_t */
struct handle_table {
  uintptr_t slots[17];
};

static struct handle_table make_handle_table(void) {
  return (struct handle_table){.slots = {[0] = (uintptr_t)malloc(sizeof(int))}};
}

static struct handle_table saved_handle_table;

void assign_call_with_integer_array_to_global_ok(void) {
  saved_handle_table = make_handle_table();
}

void assign_call_with_integer_array_to_local_leak_bad(void) {
  struct handle_table table;
  table = make_handle_table();
}

/* the fields next to an array of characters are still copied */
struct named_result {
  int code;
  char name[16];
};

static struct named_result make_named_result(void) {
  return (struct named_result){.code = 3};
}

int assign_call_with_char_array_ok(void) {
  struct named_result r;
  r = make_named_result();
  return r.code;
}

int assign_call_with_char_array_value_bad(void) {
  struct named_result r;
  r = make_named_result();
  if (r.code == 3) {
    int* q = NULL;
    return *q;
  }
  return 0;
}
