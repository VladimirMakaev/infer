/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* captured with -DLEVEL=2 -U__STDC_HOSTED__ -DGONE -UGONE -UBACK -DBACK=3: its unit's target lists
   LEVEL=2 and BACK=3 in macros, __STDC_HOSTED__ and GONE in undefined (clang's last flag wins), and
   not MODE_A */

#if LEVEL == 2
int mode_b(int x) { return x * LEVEL; }
#else
int mode_b(int x) { return x; }
#endif
