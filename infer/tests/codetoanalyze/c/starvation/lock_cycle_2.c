/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// PENDING: the third step of the cycle started in lock_cycle_1.c.

typedef union {
  char __size[40];
  long __align;
} pthread_mutex_t;
int pthread_mutex_lock(pthread_mutex_t*);
int pthread_mutex_unlock(pthread_mutex_t*);

extern pthread_mutex_t cycle_xa;
extern pthread_mutex_t cycle_xc;
extern int cycle_counter;

void FN_cycle_xc_then_xa_bad() {
  pthread_mutex_lock(&cycle_xc);
  pthread_mutex_lock(&cycle_xa);
  cycle_counter++;
  pthread_mutex_unlock(&cycle_xa);
  pthread_mutex_unlock(&cycle_xc);
}
