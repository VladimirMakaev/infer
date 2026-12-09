/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* captured with -DMODE_A -DLEVEL=1: its unit's target lists both macros */

#if defined(MODE_A) && LEVEL == 1
int mode_a(int x) { return x + LEVEL; }
#else
int mode_a(int x) { return x; }
#endif
