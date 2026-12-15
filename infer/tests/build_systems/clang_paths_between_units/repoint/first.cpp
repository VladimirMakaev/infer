/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// alias.h links to elsewhere.h while this unit is translated
#line 1 "alias.h"
int repoint_warmup_ok() { return 1; }
#line 20 "first.cpp"
int repoint_first_ok() { return 0; }
