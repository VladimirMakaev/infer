/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The specialization of a union template stays a union through the Textual
// round trip. Pulse does not track the initialization of union fields, so
// reading another member than the one written is not reported, while an
// uninitialized field of a struct specialization still is.

namespace textual_templates {

template <typename T>
union Either {
  T i;
  float f;
};

template <typename... Ts>
union Overlay {
  int i;
  float f;
};

template <typename T>
struct Pair {
  T first;
  T second;
};

int read_other_member_ok() {
  Either<int> u;
  u.f = 1.0f;
  return u.i;
}

int read_other_member_no_args_ok() {
  Overlay<> u;
  u.f = 1.0f;
  return u.i;
}

int read_uninitialized_field_bad() {
  Pair<int> p;
  p.first = 1;
  return p.second;
}

} // namespace textual_templates
