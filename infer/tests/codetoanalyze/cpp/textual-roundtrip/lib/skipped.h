/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// The capture skips this header (--skip-translation-headers), as production captures skip the
// toolchain's headers: its records reach the type environment only when something adds them.

struct SkippedBase {
  int* node;
  int count;
};

struct SkippedDerived : SkippedBase {
  int key;
};

struct SkippedHolder {
  SkippedDerived derived;
};
