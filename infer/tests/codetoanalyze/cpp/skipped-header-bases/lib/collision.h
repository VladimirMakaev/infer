/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Template template arguments are not part of a record's name in the type environment: each pair
// of specializations below gets one name, and their layouts differ.
template <class>
struct FirstTag {};

template <class>
struct SecondTag {};

template <template <class> class>
struct Pair;

template <>
struct Pair<FirstTag> {
  int* selected;
  int* other;
};

template <>
struct Pair<SecondTag> {
  int* other;
  int* selected;
};

struct Wrapper : Pair<FirstTag> {
  int extra;
};

template <template <class> class>
struct Layout;

template <>
struct Layout<FirstTag> {
  int integer;
};

template <>
struct Layout<SecondTag> {
  int* pointer;
};

struct LayoutHolder : Layout<FirstTag> {
  int other;
};
