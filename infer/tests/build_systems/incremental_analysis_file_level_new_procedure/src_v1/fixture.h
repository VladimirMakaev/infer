/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// [Left::left()] has no body in the first version; [Right::right()] has one, in use.cpp

struct Left {
  virtual void left();
};

struct Right {
  virtual void right();
};

struct Both : Left, Right {};
