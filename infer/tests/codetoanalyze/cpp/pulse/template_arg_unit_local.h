/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <cstring>

// template_arg_unit_local_a.cpp and template_arg_unit_local_b.cpp instantiate
// these templates on their own unit-local Record (same name, same layout), on a
// function and a template of their own anonymous namespace and on their own
// static function. Each unit's instantiation is a different function and must
// stay a procedure of its own: if the two shared one, the callers in one unit
// would run the other unit's body.
namespace template_arg_unit_local {

template <typename T>
T load_whole(const unsigned char* at) {
  T value;
  std::memcpy(&value, at, sizeof(T));
  return value;
}

template <typename T>
T first_field_only(int kind) {
  T value;
  value.kind = kind;
  return value;
}

// a member of a class template specialization, whose class name already
// carries the unit
template <typename T>
struct Maker {
  static T first_field_only(int kind) {
    T value;
    value.kind = kind;
    return value;
  }
};

// a long argument list holding a specialization whose own list prints as a
// hash
template <typename T>
struct Tagged {};

struct tag_with_a_name_long_enough_to_be_printed_as_a_hash {};

typedef Tagged<tag_with_a_name_long_enough_to_be_printed_as_a_hash> LongTag;

template <typename T, typename Tag, typename... Pad>
T first_field_only_tagged(int kind) {
  T value;
  value.kind = kind;
  return value;
}

// a function as the template argument
template <int* (*Get)()>
int* fetch() {
  return Get();
}

// a template as the template argument
template <template <typename> class Make, typename T>
T made(int kind) {
  return Make<T>::make(kind);
}

// a record with external linkage: the same type in both units, so one
// procedure per template
struct SharedRecord {
  int kind;
  int size;
};

} // namespace template_arg_unit_local
