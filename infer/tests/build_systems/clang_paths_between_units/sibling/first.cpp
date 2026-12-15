/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// alias.c exists while this unit is translated: it is the source of alias.h
#line 1 "alias.h"
int sibling_warmup_ok() { return 1; }
#line 20 "first.cpp"
int sibling_first_ok() { return 0; }
