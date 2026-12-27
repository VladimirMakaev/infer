/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// second version of the edited file: weak_to_plain is a plain definition now, strong_to_weak a
// weak one whose formal has a shorter name; each is still the only definition
int weak_to_plain(int x) { return 1; }

__attribute__((weak)) int strong_to_weak(int y) { return 1; }
