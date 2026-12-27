/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// strong definitions, in a file whose name is shorter than weak_stubs_longer_name.c's

int weak_zero_strong_one_x(void) { return 1; }

int weak_one_strong_zero_x(void) { return 0; }

int inherited_weak_zero_strong_one_x(void) { return 1; }

int pragma_weak_zero_strong_one_x(void) { return 1; }

int strong_zero_strong_one(void) { return 0; }

int c11_inline_zero_weak_zero_strong_one(void) { return 1; }
