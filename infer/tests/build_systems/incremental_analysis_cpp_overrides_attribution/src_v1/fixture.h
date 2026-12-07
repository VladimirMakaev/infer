/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// only [RightBody::right()] has a body in the first version, in use.cpp

struct NoBody {
  virtual int* get();
};

struct LeftNoBody {
  virtual void left();
};

struct RightBody {
  virtual void right();
};

struct Both : LeftNoBody, RightBody {};

struct Gate {
  virtual void touch();
};

struct Getter {
  virtual int* get();
};

struct Gated : Gate, Getter {
  void touch() override;
  int* get() override;
};
