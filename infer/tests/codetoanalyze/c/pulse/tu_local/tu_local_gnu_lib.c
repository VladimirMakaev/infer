/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The definition of tu_local_gnu_ext that its name refers to, outside the
// files that inline the one of tu_local_gnu.h.

static int tu_local_gnu_lib_storage;

int* tu_local_gnu_ext(void) { return &tu_local_gnu_lib_storage; }

int tu_local_gnu_ext_call_in_lib_ok(void) { return *tu_local_gnu_ext(); }
