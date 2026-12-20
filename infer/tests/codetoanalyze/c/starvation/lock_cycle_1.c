/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// PENDING: a lock-order cycle of three global locks whose steps live in two files
// (lock_cycle_2.c has the third). No two functions take the same two locks in reverse orders,
// so the pairwise check is silent. This suite runs the whole-program mode, which sees both
// files at once, so a cycle search is expected to report one row here later; until then the
// participants are named FN_. See cpp/starvation/lock_cycles.PACKAGE.md.

typedef union {
  char __size[40];
  long __align;
} pthread_mutex_t;
int pthread_mutex_lock(pthread_mutex_t*);
int pthread_mutex_unlock(pthread_mutex_t*);

pthread_mutex_t cycle_xa;
pthread_mutex_t cycle_xb;
pthread_mutex_t cycle_xc;
int cycle_counter;

void FN_cycle_xa_then_xb_bad() {
  pthread_mutex_lock(&cycle_xa);
  pthread_mutex_lock(&cycle_xb);
  cycle_counter++;
  pthread_mutex_unlock(&cycle_xb);
  pthread_mutex_unlock(&cycle_xa);
}

void FN_cycle_xb_then_xc_bad() {
  pthread_mutex_lock(&cycle_xb);
  pthread_mutex_lock(&cycle_xc);
  cycle_counter++;
  pthread_mutex_unlock(&cycle_xc);
  pthread_mutex_unlock(&cycle_xb);
}
