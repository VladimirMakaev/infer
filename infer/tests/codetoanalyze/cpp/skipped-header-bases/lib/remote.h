/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

struct RemoteNode {
  int value;
  virtual ~RemoteNode();
};

struct HeaderNode {
  int value;
  virtual ~HeaderNode() {}
};

struct PooledArrayNode {
  int value;
  static void operator delete[](void* p) noexcept;
};
