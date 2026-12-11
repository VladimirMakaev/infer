/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* The second version of owner.c: [moved] and [guard] are defined in destination.c now. */

/* the same in both versions: reported after each capture */
int control_bad(void) {
  int* p = 0;
  return *p;
}
