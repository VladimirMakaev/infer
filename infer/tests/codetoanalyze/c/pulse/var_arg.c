/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>
#include <stdarg.h>

int sum(int n, ...) {
  va_list args;
  va_start(args, n);
  int sum = 0;
  for (int i = 0; i < n; i++) {
    sum += va_arg(args, int);
  }
  va_end(args);
  return sum;
}

void sum_one_then_npe_bad() {
  int one = sum(1, 1);
  int* p = NULL;
  *p = one;
}

// we run out of loop iterations before reaching 4
void FN_sum_four_then_npe_bad() {
  int four = sum(4, 1, 1, 1, 1);
  int* p = NULL;
  *p = four;
}

// we run out of loop iterations before reaching 4
void FN_sum_then_reachable_npe_bad() {
  int four = sum(4, 1, 1, 1, 1);
  if (four == 4) {
    int* p = NULL;
    *p = 42;
  }
}

void sum_then_unreachable_npe_ok() {
  int one = sum(1, 1);
  if (one == 4) {
    int* p = NULL;
    *p = 42;
  }
}

int unknown_sum(int n, ...);

void unknown_sum_one_then_npe_bad() {
  int one = unknown_sum(1, 1);
  int* p = NULL;
  *p = one;
}

void unknown_sum_four_then_npe_bad() {
  int four = unknown_sum(4, 1, 1, 1, 1);
  int* p = NULL;
  *p = four;
}

void va_set_ptr(int n, ...) {
  va_list args;
  va_start(args, n);
  char** p = va_arg(args, char**);
  *p = (char*)malloc(4);
  va_end(args);
}

void va_arg_out_param_ok() {
  char* v;
  va_set_ptr(1, &v);
  free(v);
}

void va_arg_out_param_leak_bad() {
  char* v;
  va_set_ptr(1, &v);
}

void va_set_two_ptrs(int n, ...) {
  va_list args;
  va_start(args, n);
  char** p = va_arg(args, char**);
  char** q = va_arg(args, char**);
  *p = (char*)malloc(4);
  *q = (char*)malloc(4);
  va_end(args);
}

void va_arg_two_out_params_ok() {
  char *v, *u;
  va_set_two_ptrs(2, &v, &u);
  free(v);
  free(u);
}

// the first allocation is overwritten by the second one, which is reported in
// [va_set_two_ptrs] like for aliased non-variadic out-parameters
void va_arg_same_out_param_twice_bad() {
  char* v;
  va_set_two_ptrs(2, &v, &v);
  free(v);
}

void va_set_ptrs_loop(int n, ...) {
  va_list args;
  va_start(args, n);
  for (int i = 0; i < n; i++) {
    char** p = va_arg(args, char**);
    *p = (char*)malloc(4);
  }
  va_end(args);
}

void va_arg_out_param_loop_ok() {
  char* v;
  va_set_ptrs_loop(1, &v);
  free(v);
}

void* va_multi_malloc(int n, ...) {
  va_list args;
  va_start(args, n);
  char* start = (char*)malloc(4 * n);
  if (!start)
    return 0;
  char* res = start;
  for (int i = 0; i < n; i++) {
    char** p = va_arg(args, char**);
    *p = res;
    res += 4;
  }
  va_end(args);
  return start;
}

void va_multi_malloc_out_params_ok() {
  char *v, *u;
  if (!va_multi_malloc(2, &v, &u)) {
    return;
  }
  free(v);
}

// the out-parameters are not written when malloc fails
void va_multi_malloc_unchecked_bad() {
  char *v, *u;
  va_multi_malloc(2, &v, &u);
  free(v);
}

void va_set_ptr_with_copy(int n, ...) {
  va_list args, copy;
  va_start(args, n);
  va_copy(copy, args);
  char** p = va_arg(copy, char**);
  *p = (char*)malloc(4);
  va_end(copy);
  va_end(args);
}

void va_copy_out_param_ok() {
  char* v;
  va_set_ptr_with_copy(1, &v);
  free(v);
}

void va_set_ptr_after_variadic_call(int n, ...) {
  va_list args;
  va_start(args, n);
  char* tmp;
  va_set_ptr(1, &tmp);
  free(tmp);
  char** p = va_arg(args, char**);
  *p = (char*)malloc(4);
  va_end(args);
}

void va_arg_after_variadic_call_ok() {
  char* v;
  va_set_ptr_after_variadic_call(1, &v);
  free(v);
}

int va_read_int_ptr(int n, ...) {
  va_list args;
  va_start(args, n);
  int* p = va_arg(args, int*);
  int x = *p;
  va_end(args);
  return x;
}

void va_read_initialized_ok() {
  int x = 0;
  va_read_int_ptr(1, &x);
}

void va_read_uninitialized_bad() {
  int x;
  va_read_int_ptr(1, &x);
}

void va_set_int_ptr(int n, ...) {
  va_list args;
  va_start(args, n);
  int* p = va_arg(args, int*);
  *p = 42;
  va_end(args);
}

void va_write_null_bad() { va_set_int_ptr(1, NULL); }

// A [va_list] is modelled as a cursor and nothing else. The variadic arguments
// travel separately, in the globals [__infer_va_args_global_n] bound at the
// call site of the variadic function, and [va_arg] can name one of those
// globals only when the cursor is a known constant. So the position of the
// argument read from a [va_list] parameter is not known, and a [va_list] handed
// to another function carries nothing about the arguments themselves.
//
// The two known limitations below follow from that, and both are kept on
// purpose: each way of removing one inside the [va_arg] model removes a real
// report of the same shape with it. See [va_leak_from_list] and
// [va_list_out_param_untouched_bad].

// known limitation: reported whatever the caller does with the argument, so
// this is a false positive for [FP_va_list_out_param_ok] and a true positive
// for [va_list_out_param_never_freed_bad]. Giving the result of an
// unknown-position [va_arg] an escaping value instead of a fresh one would
// silence this report, and would silence [va_leak_from_list] with it.
void va_set_from_list(va_list args) {
  char** p = va_arg(args, char**);
  *p = (char*)malloc(4);
}

void va_set_ptr_with_list(int n, ...) {
  va_list args;
  va_start(args, n);
  va_set_from_list(args);
  va_end(args);
}

// known limitation: [va_set_from_list] does write [v], but through an argument
// it cannot place, so the write is invisible here. Havocking the variadic
// arguments whenever a [va_list] escapes would silence this report, and would
// silence [va_list_out_param_untouched_bad] with it.
void FP_va_list_out_param_ok() {
  char* v;
  va_set_ptr_with_list(1, &v);
  free(v);
}

// the same shape as [va_set_from_list], but no caller frees the block, so the
// leak is real: this report must survive any change aimed at the false positive
// above
void va_leak_from_list(va_list args) {
  char** p = va_arg(args, char**);
  *p = (char*)malloc(4);
}

void va_leak_ptr_with_list(int n, ...) {
  va_list args;
  va_start(args, n);
  va_leak_from_list(args);
  va_end(args);
}

// the leak is reported in [va_leak_from_list], like for [va_set_two_ptrs]
void va_list_out_param_never_freed_bad() {
  char* v;
  va_leak_ptr_with_list(1, &v);
}

// a [va_list] handed to a function that reads nothing from it leaves the
// out-parameter genuinely uninitialized: this report must survive any change
// aimed at [FP_va_list_out_param_ok]
void va_ignores_list(va_list args) {}

void va_ignore_ptr_with_list(int n, ...) {
  va_list args;
  va_start(args, n);
  va_ignores_list(args);
  va_end(args);
}

void va_list_out_param_untouched_bad() {
  char* v;
  va_ignore_ptr_with_list(1, &v);
  free(v);
}

// [va_end] is given the address of the [va_list] and nothing else, so it can
// only end that [va_list]: it does not own the storage of the [va_list], and
// the storage must still be valid when it is called. Outside the two known
// limitations at the end, every [va_start] or [va_copy] below is ended in the
// same function, as C requires, and every pointer read with [va_arg] is passed
// as an [int*].

void va_end_through_alias_ok(int n, ...) {
  va_list args;
  va_list* list = &args;
  va_start(*list, n);
  va_end(*list);
}

void va_end_null_list_bad(int n, ...) {
  va_list args;
  va_list* list = NULL;
  va_start(args, n);
  va_end(*list);
  va_end(args);
}

void va_end_heap_list_ok(int n, ...) {
  va_list* args = (va_list*)malloc(sizeof(va_list));
  if (!args) {
    return;
  }
  va_start(*args, n);
  va_end(*args);
  free(args);
}

void va_end_heap_list_leak_bad(int n, ...) {
  va_list* args = (va_list*)malloc(sizeof(va_list));
  if (!args) {
    return;
  }
  va_start(*args, n);
  va_end(*args);
}

void va_end_freed_list_bad(int n, ...) {
  va_list* args = (va_list*)malloc(sizeof(va_list));
  if (!args) {
    return;
  }
  va_start(*args, n);
  free(args);
  va_end(*args);
}

struct va_holder {
  int* data;
  va_list args;
};

void va_end_member_list(struct va_holder* h, int n, ...) {
  va_start(h->args, n);
  va_end(h->args);
}

// the field next to the [va_list] keeps its value
void va_end_keeps_sibling_field_ok() {
  int x = 0;
  struct va_holder h;
  h.data = &x;
  va_end_member_list(&h, 1, 2);
  *h.data = 1;
}

// true positive control: the null pointer next to the [va_list] stays null
void va_end_keeps_null_sibling_field_bad() {
  struct va_holder h;
  h.data = NULL;
  va_end_member_list(&h, 1, 2);
  *h.data = 1;
}

// ending a copy leaves the original where it was, and the other way round
void va_end_copy_then_set_int_ptr(int n, ...) {
  va_list args, copy;
  va_start(args, n);
  va_copy(copy, args);
  va_end(copy);
  int* p = va_arg(args, int*);
  *p = 42;
  va_end(args);
}

void va_end_copy_then_write_null_bad() {
  va_end_copy_then_set_int_ptr(1, (int*)NULL);
}

void va_end_copy_then_write_ok() {
  int x;
  va_end_copy_then_set_int_ptr(1, &x);
}

void va_end_original_then_set_int_ptr(int n, ...) {
  va_list args, copy;
  va_start(args, n);
  va_copy(copy, args);
  va_end(args);
  int* p = va_arg(copy, int*);
  *p = 42;
  va_end(copy);
}

void va_end_original_then_write_null_bad() {
  va_end_original_then_set_int_ptr(1, (int*)NULL);
}

// a helper that copies the list and ends its own copy leaves the list of its
// caller where it was
int* va_first_int_ptr_of_copy(va_list* args) {
  va_list copy;
  va_copy(copy, *args);
  int* p = va_arg(copy, int*);
  va_end(copy);
  return p;
}

void va_copy_in_helper_then_set_int_ptr(int n, ...) {
  va_list args;
  va_start(args, n);
  va_first_int_ptr_of_copy(&args);
  int* p = va_arg(args, int*);
  *p = 42;
  va_end(args);
}

void va_copy_in_helper_then_write_null_bad() {
  va_copy_in_helper_then_set_int_ptr(1, (int*)NULL);
}

void va_copy_in_helper_then_write_ok() {
  int x;
  va_copy_in_helper_then_set_int_ptr(1, &x);
}

// starting the [va_list] again after [va_end] reads from the first argument
void va_restart_then_set_int_ptr(int n, ...) {
  va_list args;
  va_start(args, n);
  va_end(args);
  va_start(args, n);
  int* p = va_arg(args, int*);
  *p = 42;
  va_end(args);
}

void va_restart_then_write_null_bad() {
  va_restart_then_set_int_ptr(1, (int*)NULL);
}

void va_arg_after_end_set_int_ptr(int n, ...) {
  va_list args;
  va_start(args, n);
  va_end(args);
  int* p = va_arg(args, int*);
  *p = 42;
}

// known limitation: reading a [va_list] after [va_end] is undefined behaviour,
// which is not reported; the value read is unknown rather than the first
// argument
void FN_va_arg_after_end_bad() { va_arg_after_end_set_int_ptr(1, (int*)NULL); }

// known limitation: ending the same [va_list] twice is not reported either
void FN_va_end_twice_bad(int n, ...) {
  va_list args;
  va_start(args, n);
  va_end(args);
  va_end(args);
}
