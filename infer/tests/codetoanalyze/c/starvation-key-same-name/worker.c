/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// see ../starvation-key/worker.c, analysed together with this file here

#include "../starvation-key/locks.h"

static struct Connection right_connection;

void right_relock_bad(void) {
  pthread_mutex_lock(&right_connection.mutex);
  pthread_mutex_lock(&right_connection.mutex);
  pthread_mutex_unlock(&right_connection.mutex);
  pthread_mutex_unlock(&right_connection.mutex);
}
