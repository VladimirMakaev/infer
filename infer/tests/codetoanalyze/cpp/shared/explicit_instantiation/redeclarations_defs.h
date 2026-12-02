/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Included by redeclarations.cpp after its declarations of Fwd.
namespace extern_template_frontend {

template <>
struct Fwd<int> {
  int unused() const { return 2; }
};

template <class T>
struct Repeated {
  constexpr int value() const { return 2; }
};

extern template struct Repeated<int>;

// instantiates the body of Repeated<int>::value in the including file
static_assert(Repeated<int>{}.value() == 2, "constant member");

} // namespace extern_template_frontend
