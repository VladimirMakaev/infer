/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "fixture.h"

// overrides, defined here so that the type environment of this file has them
struct NoBodyDerived : NoBody {
  int n = 0;
  int* get() override { return &n; }
};

struct LeftNoBodyDerived : LeftNoBody {
  void left() override {}
};

struct RightBodyDerived : RightBody {
  void right() override {}
};

void RightBody::right() {}

void Gated::touch() {}

int* Gated::get() { return nullptr; }

int* call_get(Getter* p) { return p->get(); }

// [NoBody::get()], without a body until src_v2_nobody/base.cpp gives it one, decides the answer
// about [NoBody] (no): both procedures depend on it
int no_body_first() {
  NoBody x;
  return 0;
}

int no_body_second() {
  NoBody x;
  return 0;
}

// [RightBody::right()] decides the answer about [Both] (yes); [LeftNoBody::left()], looked at
// first, decides nothing: giving it a body (src_v2_left/base.cpp) invalidates neither procedure
int both_first() {
  Both x;
  return 0;
}

int both_second() {
  Both x;
  return 0;
}

// [Gate::touch()] decides the answer about [Gated]: once src_v2/base.cpp gives it a body, Pulse
// records the dynamic type of [x], analyses [call_get] for it and reports the null dereference
int gated_first_bad() {
  Gated x;
  return *call_get(&x);
}

int gated_second_bad() {
  Gated x;
  return *call_get(&x);
}
