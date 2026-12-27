/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// weak definitions, in a file whose name is longer than strong_x.c's

__attribute__((weak)) int weak_zero_strong_one_x(void) { return 0; }

__attribute__((weak)) int weak_one_strong_zero_x(void) { return 1; }

int inherited_weak_zero_strong_one_x(void) __attribute__((weak));
int inherited_weak_zero_strong_one_x(void) { return 0; }

int pragma_weak_zero_strong_one_x(void) { return 0; }
#pragma weak pragma_weak_zero_strong_one_x

__attribute__((weak)) int weak_zero_weak_one(void) { return 1; }

__attribute__((weak)) int c11_inline_zero_weak_one_x(void) { return 1; }

__attribute__((weak)) int c11_inline_one_weak_zero_x(void) { return 0; }

__attribute__((weak)) int c11_inline_zero_weak_zero_strong_one(void) { return 0; }

__attribute__((weak)) int extern_inline_one_weak_zero_x(void) { return 0; }

__attribute__((weak)) int redeclared_inline_one_weak_zero_x(void) { return 0; }

__attribute__((weak)) int prototyped_inline_one_weak_zero_x(void) { return 0; }
