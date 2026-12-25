/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

struct Person {
  int age;
  int height;
  int weight;
};

int simple_null_pointer_bad() {
  struct Person* max = NULL;
  return max->age;
}

struct Person* Person_create(int age, int height, int weight) {
  struct Person* who = NULL;
  return who;
}

int get_age(struct Person* who) { return who->age; }

int null_pointer_interproc_bad() {
  struct Person* joe = Person_create(32, 64, 140);
  return get_age(joe);
}

int negation_in_conditional_ok() {
  int* x = NULL;
  if (!x)
    return 0;
  else
    return *x; // this never happens
}

static int* return_null() { return NULL; }

void null_pointer_with_function_pointer_bad() {
  int* (*fp)();
  fp = return_null;
  int* x = fp();
  *x = 3;
}

void exit_if_null_ok(struct Person* htbl) {
  if (!htbl)
    exit(0);
  int x = htbl->age;
}

void no_check_for_null_after_realloc_bad() {
  int* p;
  p = (int*)malloc(sizeof(int) * 5);
  if (p) {
    p[3] = 42;
  }
  int* q = (int*)realloc(p, sizeof(int) * 10);
  if (!q)
    free(p);
  q[7] = 0; // NULL dereference
  free(q);
}

void assign(int* p, int n) { *p = n; }

void potentially_null_pointer_passed_as_argument_bad() {
  int* p = NULL;
  p = (int*)malloc(sizeof(int));
  assign(p, 42); // NULL dereference
  free(p);
}

void null_passed_as_argument_bad() {
  assign(NULL, 42); // NULL dereference
}

void allocated_pointer_passed_as_argument_ok() {
  int* p = NULL;
  p = (int*)malloc(sizeof(int));
  if (p) {
    assign(p, 42);
    free(p);
  }
}

int* unsafe_allocate() {
  int* p = NULL;
  p = (int*)malloc(sizeof(int));
  return p;
}

int* safe_allocate() {
  int* p = NULL;
  while (!p) {
    p = (int*)malloc(sizeof(int));
  }
  return p;
}

void function_call_can_return_null_pointer_bad() {
  int* p = NULL;
  p = unsafe_allocate();
  assign(p, 42); // NULL dereference
  free(p);
}

void function_call_returns_allocated_pointer_ok() {
  int* p = NULL;
  p = safe_allocate();
  assign(p, 42);
  free(p);
}

void sizeof_expr_ok(void) {
  struct Person* p = malloc(sizeof *p);
  if (p) {
    p->age = 42;
  }
  free(p);
}

void __attribute__((noreturn)) will_not_return();

void unreachable_null_ok() {
  int* p = NULL;
  if (p == NULL) {
    will_not_return();
  }
  *p = 42;
}

void no_ret() { will_not_return(); }

void unreachable_null_no_return_ok() {
  int* p = NULL;
  if (p == NULL) {
    no_ret(); // inter-procedural call to no_return
  }
  *p = 42;
}

struct elem {
  int tag;
};

static struct elem elems[4];

static struct elem* checked_elem(struct elem* e) {
  if (e == NULL) {
    return NULL;
  }
  return e;
}

// FP: once [k] is known to be 0, the null case of [checked_elem] merges [e]
// into the value of [k] and then learns that this value is 0; the check that an
// allocated address cannot be 0 looks [e] up under its name from before the
// merge, so the infeasible null case is kept
static void mark_elem_if_first(int k) {
  if (k == 0) {
    struct elem* e = &elems[k];
    e->tag = 1;
    checked_elem(e)->tag = 2;
  }
}

void FP_mark_first_elem_ok(void) { mark_elem_if_first(0); }

// FP: same without an access to [e] before the call
static void check_elem_if_first(int k) {
  if (k == 0) {
    struct elem* e = &elems[k];
    checked_elem(e)->tag = 2;
  }
}

void FP_check_first_elem_ok(void) { check_elem_if_first(0); }

// with [k] known to be 1 the zero lands on [e] itself, which is allocated
static void mark_elem_if_second(int k) {
  if (k == 1) {
    struct elem* e = &elems[k];
    e->tag = 1;
    checked_elem(e)->tag = 2;
  }
}

void mark_second_elem_ok(void) { mark_elem_if_second(1); }

// FP: same with an element of a local array
static int check_local_elem_if_first(int k) {
  struct elem local[4];
  local[1].tag = 1;
  if (k == 0) {
    struct elem* e = &local[k];
    checked_elem(e)->tag = 2;
  }
  return local[1].tag;
}

int FP_check_first_local_elem_ok(void) { return check_local_elem_if_first(0); }

// FP: here the value known to be 0 is the index of [local[0]], so the helper
// itself reports
static int FP_check_local_elem_if_second(int k) {
  struct elem local[4];
  local[0].tag = 1;
  if (k == 1) {
    struct elem* e = &local[k];
    checked_elem(e)->tag = 2;
  }
  return local[0].tag;
}

int check_second_local_elem_ok(void) {
  return FP_check_local_elem_if_second(1);
}

// FP: same with a local array that is dead once [&local[k]] is computed: it is
// then no longer on the stack where Pulse looks for allocated addresses either
static void check_dead_local_elem_if_first(int k) {
  struct elem local[4];
  if (k == 0) {
    struct elem* e = &local[k];
    checked_elem(e)->tag = 2;
  }
}

void FP_check_first_dead_local_elem_ok(void) {
  check_dead_local_elem_if_first(0);
}

// FP: same with an allocated array (models also mark resources that are not
// memory as allocated, e.g. a file descriptor, so an allocation alone does not
// prove that an element address is not 0)
static void check_alloc_elem_if_first(int k) {
  struct elem* a = malloc(4 * sizeof(struct elem));
  if (a == NULL) {
    return;
  }
  if (k == 0) {
    struct elem* e = &a[k];
    checked_elem(e)->tag = 2;
  }
  free(a);
}

void FP_check_first_alloc_elem_ok(void) { check_alloc_elem_if_first(0); }

static struct elem* find_elem(int k) {
  if (k >= 4) {
    return NULL;
  }
  return &elems[k];
}

void find_elem_out_of_range_bad(void) { find_elem(4)->tag = 1; }

static struct elem* elem_ptrs[4];

// the element itself is not allocated, it is a pointer that is null here
static void check_elem_ptr_if_first(int k) {
  if (k == 0) {
    checked_elem(elem_ptrs[k])->tag = 2;
  }
}

void check_first_elem_ptr_bad(void) { check_elem_ptr_if_first(0); }

extern struct elem optional_elems[4];
static struct elem weakref_elems[4] __attribute__((weakref("optional_elems")));
extern struct elem weak_elems[4] __attribute__((weak));

// an unresolved weak reference or weak symbol has address 0, and so does its
// first element
static void check_weakref_elem_if_first(int k) {
  if (k == 0) {
    checked_elem(&weakref_elems[k])->tag = 2;
  }
}

void check_first_weakref_elem_bad(void) { check_weakref_elem_if_first(0); }

static void check_weak_elem_if_first(int k) {
  if (k == 0) {
    checked_elem(&weak_elems[k])->tag = 2;
  }
}

void check_first_weak_elem_bad(void) { check_weak_elem_if_first(0); }

// an assembler directive can make a declaration weak too, and a declaration
// only available on newer systems is left unresolved on older ones
extern struct elem asm_weak_elems[4] __asm__("optional_asm_elems");
__asm__(".weak optional_asm_elems");
extern struct elem available_elems[4]
    __attribute__((availability(macos, introduced = 12.0)));

static void check_asm_weak_elem_if_first(int k) {
  if (k == 0) {
    checked_elem(&asm_weak_elems[k])->tag = 2;
  }
}

void check_first_asm_weak_elem_bad(void) { check_asm_weak_elem_if_first(0); }

static void check_available_elem_if_first(int k) {
  if (k == 0) {
    checked_elem(&available_elems[k])->tag = 2;
  }
}

void check_first_available_elem_bad(void) { check_available_elem_if_first(0); }

// FP: same with an array of external linkage defined here (the frontend does
// not tell its definitions from its declarations, which may be unresolved)
struct elem global_elems[4];

static void check_global_elem_if_first(int k) {
  if (k == 0) {
    checked_elem(&global_elems[k])->tag = 2;
  }
}

void FP_check_first_global_elem_ok(void) { check_global_elem_if_first(0); }

// a definition inherits the weak import attribute of an earlier declaration,
// yet its value is known
extern const int weak_import_flag __attribute__((weak_import));
const int weak_import_flag = 1;

int weak_import_flag_value_ok(void) {
  if (weak_import_flag == 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

#include <stdint.h>

// The low byte of the address of a 256-aligned object is 0. Pulse models a
// narrowing integral cast, and a load of one byte of a stored address, as the
// address itself, so testing that byte reads as testing the address.
struct low_item {
  int tag;
};

_Alignas(256) static struct low_item low_items[128];
_Alignas(256) static struct low_item low_one;
static struct low_item low_fallback;

static struct low_item* low_byte_checked(struct low_item* ptr) {
  if ((unsigned char)(uintptr_t)ptr == 0) {
    return NULL;
  }
  return &low_fallback;
}

static struct low_item* low_byte_matched(int index, unsigned char low) {
  if (index == low) {
    return NULL;
  }
  return &low_fallback;
}

static struct low_item* low_byte_aliased(struct low_item* ptr) {
  uintptr_t u = (uintptr_t)ptr;
  if (*(unsigned char*)&u == 0) {
    return NULL;
  }
  return &low_fallback;
}

// the cast in the callee, on an element merged with an index known to be 0
int low_byte_cast_bad(int index) {
  if (index == 0) {
    return low_byte_checked(&low_items[index])->tag;
  }
  return 0;
}

int low_byte_cast_zero_bad(void) { return low_byte_cast_bad(0); }

// the cast in the caller
int low_byte_match_bad(int index) {
  if (index == 0) {
    unsigned char low = (unsigned char)(uintptr_t)&low_items[index];
    return low_byte_matched(index, low)->tag;
  }
  return 0;
}

int low_byte_match_zero_bad(void) { return low_byte_match_bad(0); }

// a load of the low byte instead of a cast
int low_byte_alias_bad(int index) {
  if (index == 0) {
    return low_byte_aliased(&low_items[index])->tag;
  }
  return 0;
}

int low_byte_alias_zero_bad(void) { return low_byte_alias_bad(0); }

// an element of a local array at the constant index 0
int low_byte_local_bad(void) {
  _Alignas(256) struct low_item local[2];
  local[1].tag = 1;
  return low_byte_checked(&local[0])->tag + local[1].tag;
}

// FN: the zero lands directly on the address of a variable, or of an element at
// a constant index other than 0, which Pulse takes to be allocated, so the null
// case is dropped as infeasible
int FN_low_byte_var_bad(void) { return low_byte_checked(&low_one)->tag; }

int FN_low_byte_element_bad(void) {
  return low_byte_checked(&low_items[64])->tag;
}

int FN_low_byte_var_match_bad(void) {
  unsigned char low = (unsigned char)(uintptr_t)&low_one;
  return low_byte_matched(0, low)->tag;
}
