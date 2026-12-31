/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

struct RepeatedBase {
  int b;
};

namespace {
// internal linkage: each capture of an includer may define it differently
struct RepeatedItem : RepeatedBase {
  int value;
#ifdef POOL
  static void operator delete(void* p) noexcept;
#endif
};
} // namespace

// Each capture only declares one of these bases, and lays out the other one through a derived
// record that it initializes field by field.
#ifdef POOL
struct LaterLaidOut;

struct EarlierLaidOut {
  int value;
};

struct EarlierDerived : EarlierLaidOut {
  int more;
};

struct EarlierHolder {
  EarlierDerived derived;
};
#else
struct EarlierLaidOut;

struct LaterLaidOut {
  int value;
};

struct LaterDerived : LaterLaidOut {
  int more;
};

struct LaterHolder {
  LaterDerived derived;
};
#endif
