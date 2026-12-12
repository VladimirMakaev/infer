/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// A library header the capture skips (--skip-translation-headers lib/): its records reach the type
// environment only on demand, when a translated type names them.
struct Header {
  int* node;
  int count;
};

struct Impl : Header {
  int key;
};

struct Holder {
  Impl impl;
};
