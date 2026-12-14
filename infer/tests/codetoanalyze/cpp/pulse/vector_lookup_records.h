/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <string>
#include <type_traits>
#include <utility>

namespace vector_lookup {
// Classes declared in a header other than the source file's own: their members are translated
// only where translated code calls them.
struct HeaderRecord {
  std::string key;
  int value;

  explicit HeaderRecord(std::string key) : key(std::move(key)), value(0) {}
};

template <class Key>
struct HeaderTemplateRecord {
  Key key;
  int value;

  explicit HeaderTemplateRecord(Key key) : key(std::move(key)), value(0) {}
};

struct HeaderOuter {
  template <class Key>
  struct Inner {
    Key key;
    int value;

    explicit Inner(Key key) : key(std::move(key)), value(0) {}
  };
};

// For a mutable lvalue the constructor template, which marks the copy, is a better match than the
// implicit copy constructor.
struct HeaderForwardingRecord {
  std::string key;
  int value;

  explicit HeaderForwardingRecord(std::string key) : key(std::move(key)), value(0) {}
  template <class Other,
            class = typename std::enable_if<
                std::is_same<Other, HeaderForwardingRecord>::value>::type>
  HeaderForwardingRecord(Other& other) : key(other.key), value(7) {}
};

// its user-declared destructor leaves it only an implicit copy constructor
struct HeaderScalarRecord {
  int value;

  explicit HeaderScalarRecord(int value) : value(value) {}
  ~HeaderScalarRecord() {}
};

inline bool always_false() { return false; }

inline bool always_true() { return true; }

static int unreachable_null = always_false() ? *static_cast<int*>(nullptr) : 0;

static int initialized_from_null_bad = always_true() ? *static_cast<int*>(nullptr) : 0;

// copying it evaluates its default argument, which reads a global
struct CountedMember {
  int value;

  explicit CountedMember(int n) : value(n) {}
  CountedMember(const CountedMember& other, int extra = unreachable_null)
      : value(other.value + extra) {}
};

// its implicit copy constructor runs CountedMember's handwritten one
struct HeaderMemberRecord {
  int* marker;
  CountedMember member;

  explicit HeaderMemberRecord(int n) : marker(nullptr), member(n) {}
  ~HeaderMemberRecord() {
    if (marker) {
      *marker = 1;
    }
  }
};
}  // namespace vector_lookup
