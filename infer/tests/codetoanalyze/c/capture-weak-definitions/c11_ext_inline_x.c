/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "c11_external_inline.h"

// C99/C11 inline definitions that clang emits as strong external symbols all the same, in a file
// whose name is shorter than weak_stubs_longer_name.c's: not all the declarations of each function
// in this file are inline without extern

extern inline int extern_inline_one_weak_zero_x(void) { return 1; }

inline int redeclared_inline_one_weak_zero_x(void) { return 1; }
extern int redeclared_inline_one_weak_zero_x(void);

inline int prototyped_inline_one_weak_zero_x(void) { return 1; }
