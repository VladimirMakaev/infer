/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A template argument list naming a class template specialization whose own
// argument list is long is written with that specialization's digest. Box is
// instantiated below with specializations of Long that differ only in their
// first argument: they must stay distinct procedures, each with its own result.

namespace nested_template_digest {

struct Identity {
  static int* pick(int* p) { return p; }
};

struct Fallback {
  static int* pick(int* p) {
    static int fallback = 0;
    return p == nullptr ? &fallback : p;
  }
};

struct a_padding_type_with_a_long_name {};
struct another_padding_type_with_a_long_name {};

// the argument lists of these specializations are long
template <class Tag, class Pad1, class Pad2>
struct Long {
  static int* pick(int* p) { return Tag::pick(p); }
};

using LongIdentity = Long<Identity,
                          a_padding_type_with_a_long_name,
                          another_padding_type_with_a_long_name>;
using LongFallback = Long<Fallback,
                          a_padding_type_with_a_long_name,
                          another_padding_type_with_a_long_name>;

template <class T>
struct Box {
  static int* pick(int* p) { return T::pick(p); }
  int read(int* p) { return *T::pick(p); }
};

template <class T>
int read_through(const T* box, int* p) {
  return const_cast<T*>(box)->read(p);
}

int box_of_long_identity_bad() {
  Box<LongIdentity> box;
  return box.read(nullptr);
}

int box_of_long_fallback_ok() {
  Box<LongFallback> box;
  return box.read(nullptr);
}

int box_of_box_of_long_identity_bad() {
  Box<Box<LongIdentity>> box;
  return box.read(nullptr);
}

int box_of_box_of_long_fallback_ok() {
  Box<Box<LongFallback>> box;
  return box.read(nullptr);
}

int read_through_pointer_to_box_of_long_identity_bad() {
  Box<LongIdentity> box;
  return read_through(&box, nullptr);
}

int read_through_pointer_to_box_of_long_fallback_ok() {
  Box<LongFallback> box;
  return read_through(&box, nullptr);
}

// short argument lists keep their spelling
int box_of_identity_bad() {
  Box<Identity> box;
  return box.read(nullptr);
}

int box_of_fallback_ok() {
  Box<Fallback> box;
  return box.read(nullptr);
}

} // namespace nested_template_digest
