/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// C99/C11 inline definitions (inline, neither extern nor static), in a file whose name is longer
// than weak_y.c's: no symbol is emitted for them, so a call from another file links to the
// external definition

inline int c11_inline_zero_weak_one_y(void) { return 0; }

inline int c11_inline_one_weak_zero_y(void) { return 1; }
