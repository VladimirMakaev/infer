/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int weak_to_plain(int x);
int strong_to_weak(int x);

// reported once the edited file is captured again with its second version
void weak_to_plain_edit_bad(void) {
  if (weak_to_plain(0) == 1) {
    int* p = 0;
    *p = 1;
  }
}

void strong_to_weak_edit_bad(void) {
  if (strong_to_weak(0) == 1) {
    int* p = 0;
    *p = 1;
  }
}
