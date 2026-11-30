/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "sizes.h"

// The test analyses src_after/ from scratch, then src_before/ incrementally on top of its results.
// This file is the same in both: only the array lengths in sizes.h change, so no instruction does.
// The names say what the incremental analysis of src_before/ must report.

// SHRINKING_SIZE goes from 4 to 3: the write becomes out of bounds
int local_array_shrinks_bad() {
  int buf[SHRINKING_SIZE];
  buf[3] = 1;
  return buf[3];
}

// GROWING_SIZE goes from 3 to 4: the write becomes in bounds
int local_array_grows_ok() {
  int buf[GROWING_SIZE];
  buf[3] = 1;
  return buf[3];
}

// unchanged: the summary is reused and the overrun is still reported
int local_array_unchanged_bad() {
  int buf[UNCHANGED_SIZE];
  buf[3] = 1;
  return buf[3];
}
