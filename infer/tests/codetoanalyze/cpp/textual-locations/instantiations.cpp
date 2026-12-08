// Copyright (c) Facebook, Inc. and its affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

#include <vector>
#include "instantiations_macros.h"

// A copy in a template instantiation is reported with where the template is
// first instantiated. When that is in a macro expansion, the report also says
// where the macro is, also after the round trip.

template <typename X>
void copy_in_header_macro_bad(const std::vector<X>& arg) {
  auto c = arg; // creates a copy
}

template <typename X>
void copy_in_local_macro_bad(const std::vector<X>& arg) {
  auto c = arg; // creates a copy
}

template <typename X>
void copy_outside_macro_bad(const std::vector<X>& arg) {
  auto c = arg; // creates a copy
}

template <typename X>
int no_copy_in_header_macro_ok(const std::vector<X>& arg) {
  return arg.size();
}

#define COPY_IN_LOCAL_MACRO(v) copy_in_local_macro_bad(v)

void instantiate_in_header_macro(const std::vector<int>& v) {
  COPY_IN_HEADER_MACRO(v);
}

void instantiate_in_local_macro(const std::vector<int>& v) {
  COPY_IN_LOCAL_MACRO(v);
}

void instantiate_outside_macro(const std::vector<int>& v) {
  copy_outside_macro_bad(v);
}

int instantiate_in_header_macro_without_copy(const std::vector<int>& v) {
  return NO_COPY_IN_HEADER_MACRO(v);
}
