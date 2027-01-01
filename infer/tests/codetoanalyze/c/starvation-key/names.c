/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The hash of a deadlock is made of the locks it is about, digits included:
// these two self deadlocks are two findings, with two hashes.

#include "locks.h"

pthread_mutex_t line1;
pthread_mutex_t line2;

void relock_line1_bad(void) {
  pthread_mutex_lock(&line1);
  pthread_mutex_lock(&line1);
  pthread_mutex_unlock(&line1);
  pthread_mutex_unlock(&line1);
}

void relock_line2_bad(void) {
  pthread_mutex_lock(&line2);
  pthread_mutex_lock(&line2);
  pthread_mutex_unlock(&line2);
  pthread_mutex_unlock(&line2);
}
