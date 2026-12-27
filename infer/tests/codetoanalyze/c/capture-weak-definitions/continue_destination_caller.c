/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int merged_into(void);

// reported with the strong definition, whether it is in the results directory or merged into it
void strong_merged_or_kept_bad(void) {
  if (merged_into() == 1) {
    int* p = 0;
    *p = 1;
  }
}
