/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "anon.h"

namespace {
int* null_here() { return nullptr; }
} // namespace

int use_main_anon_ns() { return *null_here(); }

int use_main_lambda() {
  auto g = [](int* q) { return *q; };
  return g(nullptr);
}

int use_header(Holder& h, WithAnonMember& w) {
  return h.read() + w.member.deref() + deref_in_anon_ns() + lambda_npe() +
         kAnonEnumValue + via_template() + box_of_anon();
}
