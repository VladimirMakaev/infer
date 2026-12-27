/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

__attribute__((weak)) int gnu89_inline_one_weak_zero(void) { return 0; }

__attribute__((weak)) int gnu89_extern_inline_zero_weak_one(void) { return 1; }

__attribute__((weak)) int strong_one_weak_zero(void) { return 0; }
