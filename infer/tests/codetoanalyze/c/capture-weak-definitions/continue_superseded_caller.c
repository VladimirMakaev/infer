/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int removed_in_recapture(void);
int downgraded_in_recapture(void);

// reported once the second version and the weak definitions are merged: the strong definitions of
// the first version are obsolete
void removed_definition_bad(void) {
  if (removed_in_recapture() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void downgraded_definition_bad(void) {
  if (downgraded_in_recapture() == 1) {
    int* p = 0;
    *p = 1;
  }
}
