/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// This file and ../starvation-key-same-name/worker.c are two files with one
// base name, each self deadlocking its own object on Connection::mutex. Their
// reports have two hashes: a hash names the file by its path from the project
// root.

#include "locks.h"

static struct Connection left_connection;

void left_relock_bad(void) {
  pthread_mutex_lock(&left_connection.mutex);
  pthread_mutex_lock(&left_connection.mutex);
  pthread_mutex_unlock(&left_connection.mutex);
  pthread_mutex_unlock(&left_connection.mutex);
}
