/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct Gate {
  virtual void touch() = 0;
};

struct Base {
  virtual int* get() = 0;
};

// [Gate::touch()] decides whether Pulse records the dynamic type of a local [Derived]: only if it
// has a body, which base.cpp gives it in the second version
struct Derived : Gate, Base {
  Derived() {}
  void touch() override;
  int* get() override;
};
