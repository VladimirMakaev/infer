/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int null_deref_after_noop_recapture_bad(void) {
  int* p = 0;
  return p == 0;
}
