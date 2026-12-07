/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdio.h>
#include <stdlib.h>
#include <sys/time.h>
#include <time.h>

// Two calls to these library functions may return different values. Each
// _bad function dereferences null only when they do.

void rand_twice_differ_bad() {
  if (rand() != rand()) {
    int* p = NULL;
    *p = 42;
  }
}

static int nondet() { return rand(); }

void rand_through_callee_differ_bad() {
  if (nondet() != nondet()) {
    int* p = NULL;
    *p = 42;
  }
}

void lrand48_twice_differ_bad() {
  if (lrand48() != lrand48()) {
    int* p = NULL;
    *p = 42;
  }
}

void mrand48_twice_differ_bad() {
  if (mrand48() != mrand48()) {
    int* p = NULL;
    *p = 42;
  }
}

void getchar_two_reads_differ_bad() {
  int first = getchar();
  int second = getchar();
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

void clock_before_after_differ_bad() {
  clock_t before = clock();
  clock_t after = clock();
  if (after != before) {
    int* p = NULL;
    *p = 42;
  }
}

void getchar_unlocked_two_reads_differ_bad() {
  int first = getchar_unlocked();
  int second = getchar_unlocked();
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

// these already returned a new value on each call: they have a model, or
// they write through a pointer argument

void random_twice_differ_bad() {
  if (random() != random()) {
    int* p = NULL;
    *p = 42;
  }
}

void rand_r_twice_differ_bad(unsigned int* seed) {
  if (rand_r(seed) != rand_r(seed)) {
    int* p = NULL;
    *p = 42;
  }
}

void fgetc_two_reads_differ_bad(FILE* f) {
  if (fgetc(f) != fgetc(f)) {
    int* p = NULL;
    *p = 42;
  }
}

void getc_two_reads_differ_bad(FILE* f) {
  if (getc(f) != getc(f)) {
    int* p = NULL;
    *p = 42;
  }
}

void time_before_after_differ_bad() {
  time_t before = time(NULL);
  time_t after = time(NULL);
  if (after != before) {
    int* p = NULL;
    *p = 42;
  }
}

void gettimeofday_fields_differ_bad() {
  struct timeval tv;
  gettimeofday(&tv, NULL);
  long before = tv.tv_usec;
  gettimeofday(&tv, NULL);
  if (tv.tv_usec != before) {
    int* p = NULL;
    *p = 42;
  }
}

void clock_gettime_fields_differ_bad() {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  long before = ts.tv_nsec;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  if (ts.tv_nsec != before) {
    int* p = NULL;
    *p = 42;
  }
}

long gettimeofday_initializes_fields_ok() {
  struct timeval tv;
  gettimeofday(&tv, NULL);
  return tv.tv_sec + tv.tv_usec;
}

long clock_gettime_initializes_fields_ok() {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return ts.tv_sec + ts.tv_nsec;
}

// one call has one value
void rand_value_used_twice_ok() {
  int r = rand();
  int copy = r;
  if (copy != r) {
    int* p = NULL;
    *p = 42;
  }
}

// other unknown functions are still assumed to return the same value for the
// same arguments
int unknown_value(int);

void unknown_function_twice_same_ok() {
  if (unknown_value(1) != unknown_value(1)) {
    int* p = NULL;
    *p = 42;
  }
}

// true positive with a single call, reported either way
void rand_zero_null_deref_bad() {
  int* p = NULL;
  if (rand() == 0) {
    *p = 42;
  }
}

// the results stay within the bounds given by the C and POSIX standards
void rand_negative_ok() {
  if (rand() < 0) {
    int* p = NULL;
    *p = 42;
  }
}

void lrand48_out_of_range_ok() {
  long first = lrand48();
  long second = lrand48();
  if (first != second && (first < 0 || first >= 2147483648L)) {
    int* p = NULL;
    *p = 42;
  }
}

void getchar_above_unsigned_char_ok() {
  int first = getchar();
  int second = getchar();
  if (first != second && first > 255) {
    int* p = NULL;
    *p = 42;
  }
}

// rand() < 0.5 holds when rand() returns 0, but Pulse reads x < c as
// x <= c - 1 even when c is not an integer, so with rand() >= 0 the branch
// looks infeasible
void FN_rand_below_half_bad() {
  if (rand() < 0.5) {
    int* p = NULL;
    *p = 42;
  }
}

void rand_scaled_below_half_bad() {
  if ((double)rand() / RAND_MAX < 0.5) {
    int* p = NULL;
    *p = 42;
  }
}

// drand48 has no model: with x < c read as x <= c - 1, a bound on its result
// in [0, 1) would hide drand48_below_half_bad. Pulse knows nothing about the
// result and assumes that two calls return the same value, as before.
void drand48_below_half_bad() {
  if (drand48() < 0.5) {
    int* p = NULL;
    *p = 42;
  }
}

void drand48_above_half_bad() {
  if (drand48() > 0.5) {
    int* p = NULL;
    *p = 42;
  }
}

// not a limitation of a model: drand48 has none, and this is reported because
// Pulse does not know that the result is in [0, 1)
void drand48_range_ok() {
  double a = drand48();
  if (a < 0.0 || a >= 1.0) {
    int* p = NULL;
    *p = 42;
  }
}

void FN_drand48_twice_differ_bad() {
  if (drand48() != drand48()) {
    int* p = NULL;
    *p = 42;
  }
}

// srand restarts the sequence, so both calls return the same value, but Pulse
// does not know that the second call depends on the seed
void FP_rand_after_same_seed_ok() {
  srand(1);
  int first = rand();
  srand(1);
  int second = rand();
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

void FP_lrand48_after_same_seed_ok() {
  srand48(7);
  long first = lrand48();
  srand48(7);
  long second = lrand48();
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

// a successful ungetc makes the next read return the character pushed back,
// but Pulse does not know that
void FP_getchar_after_pushback_ok() {
  if (ungetc('x', stdin) == EOF) {
    return;
  }
  int first = getchar();
  if (ungetc('x', stdin) == EOF) {
    return;
  }
  int second = getchar();
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

// the path where all five pairs of reads are equal is feasible, but it is
// dropped when the 32 paths exceed the default --pulse-max-disjuncts
static int pair_differs() {
  int first = getchar();
  int second = getchar();
  return first != second;
}

void FN_five_equal_pairs_bad() {
  unsigned score = 0;
  if (pair_differs()) {
    score |= 1;
  }
  if (pair_differs()) {
    score |= 2;
  }
  if (pair_differs()) {
    score |= 4;
  }
  if (pair_differs()) {
    score |= 8;
  }
  if (pair_differs()) {
    score |= 16;
  }
  if (score == 0) {
    int* p = NULL;
    *p = 42;
  }
}
