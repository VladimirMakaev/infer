/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct Owner {
  int value;
};

struct ForwardAction {
  explicit ForwardAction(Owner&);
};

struct ReverseAction {
  explicit ReverseAction(Owner&);
};
