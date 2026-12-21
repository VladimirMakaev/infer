/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// template_arg_unit_local_text_a.cpp defines these specializations and
// template_arg_unit_local_text_b.cpp calls them: they have external linkage,
// so both units must give them one name, whatever their arguments spell.
namespace template_arg_unit_local_text {

template <unsigned N>
struct Text {
  char value[N];
  constexpr Text(const char (&text)[N]) {
    for (unsigned i = 0; i < N; ++i) {
      value[i] = text[i];
    }
  }
};

template <Text Value>
int* null_pointer();

// the lambda of an inline variable is one type in every unit
inline constexpr auto shared_callable = [] { return 0; };

using SharedCallable = decltype(shared_callable);

template <typename T>
int* null_pointer_of();

} // namespace template_arg_unit_local_text
