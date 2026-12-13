/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a no longer calls b, so there is no recursion cycle left: b must be analysed
// again with a's summary, as in a clean analysis
int* a(int n) { return nullptr; }
