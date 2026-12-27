/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// compiled with -fgnu89-inline: an inline definition is emitted as a strong external symbol, and
// an extern inline one is only for inlining
inline int gnu89_inline_one_weak_zero(void) { return 1; }

extern inline int gnu89_extern_inline_zero_weak_one(void) { return 0; }

int strong_one_weak_zero(void) { return 1; }
