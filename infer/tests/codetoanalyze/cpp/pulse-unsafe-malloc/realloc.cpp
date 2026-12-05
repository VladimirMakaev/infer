/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cerrno>
#include <cstdint>
#include <cstdlib>

// --pulse-unsafe-malloc assumes that realloc(NULL, size), which is
// malloc(size), succeeds. realloc of a non-NULL pointer keeps its NULL result,
// as without the option: the size may be zero, or a computation that Pulse
// does not model may make it zero. codetoanalyze/c/pulse/realloc.c has the
// realloc(NULL, size) functions without the option.

// realloc(NULL, size) is malloc(size)
int realloc_of_null_unchecked_ok() {
  int* p = (int*)realloc(NULL, sizeof(int));
  *p = 42;
  int r = *p;
  free(p);
  return r;
}

int std_realloc_of_null_unchecked_ok() {
  int* p = (int*)std::realloc(NULL, sizeof(int));
  *p = 42;
  int r = *p;
  std::free(p);
  return r;
}

void realloc_of_null_unknown_size_checked_ok(size_t n) {
  char* p = (char*)realloc(NULL, n);
  if (p == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(p);
}

void realloc_of_null_zero_size_ok() {
  char* p = (char*)realloc(NULL, 0);
  if (p == NULL) {
    int* n = NULL;
    *n = 42;
  }
  free(p);
}

void realloc_of_null_leak_bad() { int* p = (int*)realloc(NULL, sizeof(int)); }

int* realloc_to(int* p, size_t n) { return (int*)realloc(p, n); }

void realloc_to_of_null_unchecked_ok() {
  int* q = realloc_to(NULL, sizeof(int));
  *q = 42;
  free(q);
}

// a character stack that grows with realloc
struct char_stack {
  char* base;
  size_t size;
  size_t capacity;
};

void char_stack_push(struct char_stack* s, char c) {
  if (s->size == s->capacity) {
    size_t capacity = s->capacity == 0 ? 16 : 2 * s->capacity;
    s->base = (char*)realloc(s->base, capacity);
    s->capacity = capacity;
  }
  s->base[s->size] = c;
  s->size++;
}

// pushes a terminator, pops it again and returns the base
const char* char_stack_c_str(struct char_stack* s) {
  char_stack_push(s, '\0');
  s->size--;
  return s->base;
}

// the first push is realloc(NULL, 16)
char char_stack_c_str_read_ok() {
  struct char_stack s = {NULL, 0, 0};
  char_stack_push(&s, 'a');
  char r = char_stack_c_str(&s)[0];
  free(s.base);
  return r;
}

void char_stack_fill(struct char_stack* s);

// the stack is unknown after char_stack_fill, so pushing the terminator may
// realloc a non-NULL base
char FP_char_stack_unknown_fill_c_str_read_ok() {
  struct char_stack s = {NULL, 0, 0};
  char_stack_fill(&s);
  char r = char_stack_c_str(&s)[0];
  free(s.base);
  return r;
}

// custom allocators, see Makefile
void* my_malloc(size_t size);
void my_free(void* p);
void* my_realloc(void* p, size_t size);

// custom reallocators may return NULL for any pointer and size, with or
// without the option
void custom_realloc_of_null_unchecked_bad() {
  int* q = (int*)my_realloc(NULL, sizeof(int));
  *q = 42;
  my_free(q);
}

// realloc of a non-NULL pointer keeps its NULL result, even for a size that is
// not zero
int FP_realloc_unchecked_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return -1;
  }
  int* q = (int*)realloc(p, 2 * sizeof(int));
  q[1] = 42;
  int r = q[1];
  free(q);
  return r;
}

int std_realloc_zero_size_unchecked_bad() {
  int* p = (int*)std::malloc(sizeof(int));
  char* q = (char*)std::realloc(p, 0);
  *q = 'a';
  std::free(q);
  return 0;
}

void FP_realloc_overwrites_original_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  p = (int*)realloc(p, 2 * sizeof(int)); // the NULL result leaks the old block
  free(p);
}

int realloc_tmp_variable_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return -1;
  }
  int* tmp = (int*)realloc(p, 2 * sizeof(int));
  if (tmp == NULL) {
    free(p); // a failed realloc leaves p allocated
    return -1;
  }
  p = tmp;
  p[1] = 42;
  free(p);
  return 0;
}

void use_original_after_realloc_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, 2 * sizeof(int));
  if (q == NULL) {
    free(p);
    return;
  }
  *p = 42; // a successful realloc frees p
  free(q);
}

// p may be non-NULL and n may be zero
void realloc_unknown_size_unchecked_bad(int* p, size_t n) {
  int* q = (int*)realloc(p, n);
  *q = 42;
  free(q);
}

void FP_deref_realloc_nonzero_size_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = realloc_to(p, 2 * sizeof(int));
  *q = 42;
  free(q);
}

void deref_realloc_zero_size_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  char* q = (char*)realloc_to(p, 0);
  *q = 'a';
  free(q);
}

void realloc_zero_size_unchecked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  char* q = (char*)realloc(p, 0);
  *q = 'a';
  free(q);
}

// see FP_realloc_zero_size_ok in codetoanalyze/c/pulse/realloc.c
void FP_realloc_zero_size_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  p = (int*)realloc(p, 0);
  free(p);
}

// see FN_realloc_zero_size_double_free_bad in codetoanalyze/c/pulse/realloc.c
void FN_realloc_zero_size_double_free_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, 0);
  if (q == NULL) {
    free(p);
    return;
  }
  free(q);
}

void realloc_zero_size_use_original_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, 0);
  if (q == NULL) {
    free(p); // see FN_realloc_zero_size_double_free_bad
    return;
  }
  *p = 42; // a successful realloc frees p
  free(q);
}

void realloc_size_tested_zero_unchecked_bad(int* p, size_t n) {
  if (n != 0) {
    return;
  }
  char* q = (char*)realloc(p, n);
  *q = 'a';
  free(q);
}

void realloc_zero_size_checked_after_call_bad(size_t n) {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, n);
  if (q == NULL && n == 0) {
    int* z = NULL;
    *z = 42;
  }
  if (q == NULL) {
    free(p); // see FN_realloc_zero_size_double_free_bad
    return;
  }
  free(q);
}

void realloc_zero_size_checked_after_helper_bad(size_t n) {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = realloc_to(p, n);
  if (q == NULL && n == 0) {
    int* z = NULL;
    *z = 42;
  }
  if (q == NULL) {
    free(p);
    return;
  }
  free(q);
}

void realloc_param_zero_size_checked_after_call_bad(int* p, size_t n) {
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, n);
  if (q == NULL && n == 0) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

// with a non-zero size, NULL would be an allocation failure
void FP_realloc_failure_checked_after_call_ok(int* p, size_t n) {
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, n);
  if (q == NULL && n != 0) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

int* grow_or_give_up(int* p, size_t n, int give_up) {
  if (give_up) {
    free(p);
    return NULL;
  }
  return (int*)realloc(p, n);
}

void FP_grow_unchecked_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = grow_or_give_up(p, 2 * sizeof(int), 0);
  *q = 42;
  free(q);
}

void grow_or_give_up_unchecked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = grow_or_give_up(p, 2 * sizeof(int), 1);
  *q = 42;
  free(q);
}

void grow_or_give_up_checked_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = grow_or_give_up(p, 2 * sizeof(int), 1);
  if (q != NULL) {
    *q = 42;
  }
  free(q);
}

void custom_realloc_unchecked_bad() {
  int* p = (int*)my_malloc(sizeof(int));
  int* q = (int*)my_realloc(p, 2 * sizeof(int));
  *q = 42;
  my_free(q);
}

void custom_realloc_zero_size_unchecked_bad() {
  int* p = (int*)my_malloc(sizeof(int));
  char* q = (char*)my_realloc(p, 0);
  *q = 'a';
  my_free(q);
}

void custom_realloc_zero_size_checked_after_call_bad(size_t n) {
  int* p = (int*)my_malloc(sizeof(int));
  int* q = (int*)my_realloc(p, n);
  if (q == NULL && n == 0) {
    int* z = NULL;
    *z = 42;
  }
  if (q == NULL) {
    my_free(p);
    return;
  }
  my_free(q);
}

// sizes that are zero at run time only after a narrowing conversion or a
// wraparound, which Pulse does not model
void realloc_narrowed_size_checked_bad(size_t n) {
  if (n < 256 || n > 511) {
    return;
  }
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, (uint8_t)n);
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

int* realloc_narrowed(int* p, size_t n) { return (int*)realloc(p, (uint8_t)n); }

void realloc_narrowed_size_helper_checked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = realloc_narrowed(p, 256);
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

void realloc_wrapped_size_checked_bad(size_t n) {
  if (n != SIZE_MAX) {
    return;
  }
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, n + 1);
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

// testing n does not test its narrowed copy
void realloc_narrowed_after_test_checked_bad(size_t n) {
  if (n == 0) {
    return;
  }
  uint8_t m = (uint8_t)n;
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, m);
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

// even a constant size that is not zero keeps the NULL result
void FP_realloc_constant_size_checked_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, 2 * sizeof(int));
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

void realloc_wrapped_constant_size_checked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, SIZE_MAX + 1);
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

void realloc_narrowed_constant_size_checked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, (uint8_t)256);
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

// the conversions to bool and from floating point are not in the captured size
void realloc_bool_to_zero_checked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, (size_t)((bool)2 - 1));
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

void realloc_float_rounding_to_zero_checked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)realloc(p, (size_t)((int)(float)16777217 - 16777216));
  if (q == NULL) {
    int* z = NULL;
    *z = 42;
  }
  free(q);
}

// a wrapper matched by the custom realloc pattern that rejects large sizes
void* my_realloc_bounded(void* p, size_t n) {
  if (n > 64) {
    errno = EINVAL;
    return NULL;
  }
  return realloc(p, n);
}

void custom_realloc_rejected_size_checked_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int* q = (int*)my_realloc_bounded(p, 128);
  if (q == NULL) {
    free(p);
    int* z = NULL;
    *z = 42;
  }
  free(q);
}
