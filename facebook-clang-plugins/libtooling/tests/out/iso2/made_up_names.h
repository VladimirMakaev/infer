/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Declarations whose names the plugin makes up from their file. The same file
// is under out/iso1/ and out/iso2/: with NAMES_RELATIVE_TO=tests and
// NAMES_ISOLATION_ROOT=out both are spelled out/isolation/made_up_names.h.
#pragma once

struct WithAnonMember {
  struct {
    int get() const { return 0; }
  } member;
};

namespace {
inline int in_anon_ns() { return 1; }
} // namespace

template <class F>
int call_it(F f) {
  return f();
}

inline int via_template() {
  return call_it([]() { return in_anon_ns(); });
}
