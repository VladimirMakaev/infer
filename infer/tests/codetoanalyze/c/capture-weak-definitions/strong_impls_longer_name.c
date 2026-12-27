/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// strong definitions, in a file whose name is longer than weak_y.c's

int weak_zero_strong_one_y(void) { return 1; }

int weak_one_strong_zero_y(void) { return 0; }

int strong_zero_strong_one(void) { return 1; }
