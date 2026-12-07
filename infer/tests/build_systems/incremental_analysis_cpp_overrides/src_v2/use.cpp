/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "fixture.h"

int* invoke(Base* b) { return b->get(); }

// asks about [Derived] first
void warm() { Derived d; }

// asks about [Derived] again: it depends on [Gate::touch()] too
int stale_bad() {
  Derived d;
  return *invoke(&d);
}

void Derived::touch() {}

int* Derived::get() { return nullptr; }
