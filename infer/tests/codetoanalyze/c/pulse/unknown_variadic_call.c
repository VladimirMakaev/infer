/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// Functions without a body whose arguments after the declared parameters are
// passed in `...`. Nothing says those arguments are only read, so a pointer
// among them may be written through, as with an out-parameter.

struct Req {
  int id;
};

struct Big {
  long a;
  long b;
  long c;
  long d;
};

int get_info(void* h, int what, ...);
int get_info_fixed(void* h, int what, struct Req** out);
struct Big get_big(void* h, ...);
void log_values(const char* fmt, ...);

void variadic_outparam_ok(void* h) {
  struct Req* r = NULL;
  if (get_info(h, 1, &r) != 0) {
    return;
  }
  r->id = 0;
}

// the same out-parameter declared as a parameter
void fixed_outparam_ok(void* h) {
  struct Req* r = NULL;
  if (get_info_fixed(h, 1, &r) != 0) {
    return;
  }
  r->id = 0;
}

// a struct returned in memory takes a parameter of its own after the
// arguments in `...`; the out-parameter is still one of them
void variadic_outparam_struct_return_ok(void* h) {
  struct Req* r = NULL;
  struct Big b = get_big(h, &r);
  if (b.a != 0) {
    return;
  }
  r->id = 0;
}

// the pointer is not passed, so the call cannot set it
void null_not_passed_bad(void* h) {
  struct Req* r = NULL;
  get_info(h, 1);
  r->id = 0;
}

// the pointer is passed by value, so the call cannot change it
void null_passed_by_value_bad(void* h) {
  struct Req* r = NULL;
  get_info(h, 1, r);
  r->id = 0;
}

// the pointer is passed through a pointer to const, so the call cannot set it
void null_passed_through_pointer_to_const_bad(void* h) {
  struct Req* r = NULL;
  struct Req* const* pr = &r;
  get_info(h, 1, pr);
  r->id = 0;
}

// a callee without a body may keep a pointer it is given, so memory passed to
// it is no longer reported as leaked, as for a declared pointer parameter
void FN_leak_passed_to_variadic_bad(void) {
  char* p = malloc(4);
  log_values("%p", p);
}

int next_value(int key, ...);
int next_value_fixed(int key, int* counter);

// a callee may advance a counter passed in `...` and return its old value, so
// two calls with the same arguments may return 0 then 1
void repeated_calls_may_differ_bad(void) {
  int n = 0;
  if (next_value(0, &n) == 0 && next_value(0, &n) == 1) {
    int* p = NULL;
    *p = 1;
  }
}

// the same calls with the counter declared as a parameter
void repeated_calls_may_differ_fixed_bad(void) {
  int n = 0;
  if (next_value_fixed(0, &n) == 0 && next_value_fixed(0, &n) == 1) {
    int* p = NULL;
    *p = 1;
  }
}

// the suite skips the analysis of the procedures whose name starts with
// nullable_return_skipped: this one has a body, so the pointer it is given in
// `...` is not assumed written and the null dereference is still reported
int nullable_return_skipped_variadic(int tag, ...) { return tag; }

void null_passed_to_skipped_definition_bad(void) {
  struct Req* r = NULL;
  if (nullable_return_skipped_variadic(1, &r) == 1) {
    r->id = 0;
  }
}
