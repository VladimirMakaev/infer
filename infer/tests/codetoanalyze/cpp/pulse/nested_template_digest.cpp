/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A long template argument list naming a class template specialization whose
// own argument list is long is hashed with that specialization's digest. Box
// is instantiated below with specializations of Long that differ only in their
// first argument: they must stay distinct procedures, each with its own result.

#include <string>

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

// Pointer arguments compose with the qualifiers of each layer: a pointer to a
// const Long and a const pointer to it are different arguments, so the classes
// nested in their Wrapper specializations (which Infer names after the
// enclosing specialization) stay apart and dispatch to their own value().
struct Base {
  virtual int value() { return 0; }
  virtual ~Base() {}
};

template <class T>
int tag();
template <>
int tag<const LongIdentity*>() {
  return 1;
}
template <>
int tag<LongIdentity* const>() {
  return 0;
}
template <>
int tag<const LongFallback*>() {
  return 1;
}
template <>
int tag<LongFallback* const>() {
  return 0;
}

template <class T>
struct Wrapper {
  struct Inner : Base {
    int value() override { return tag<T>(); }
  };
};

// the const pointer is instantiated first here
Base* make_const_pointer() { return new Wrapper<LongIdentity* const>::Inner; }
Base* make_pointer_to_const() {
  return new Wrapper<const LongIdentity*>::Inner;
}
// and the pointer to const first here
Base* make_pointer_to_const_first() {
  return new Wrapper<const LongFallback*>::Inner;
}
Base* make_const_pointer_second() {
  return new Wrapper<LongFallback* const>::Inner;
}

int pointer_to_const_bad() {
  Base* b = make_pointer_to_const();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int const_pointer_ok() {
  Base* b = make_const_pointer();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int pointer_to_const_first_bad() {
  Base* b = make_pointer_to_const_first();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int const_pointer_second_ok() {
  Base* b = make_const_pointer_second();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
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

// The taint configuration names the source by its short spelling, which a
// list naming std::string keeps (.inferconfig: specimen_source, control_source
// and specimen_sink).
template <class T>
int specimen_source() {
  return 1;
}

int control_source() { return 1; }

void specimen_sink(int n) {}

void specialized_taint_bad() { specimen_sink(specimen_source<std::string>()); }

void other_specialization_ok() { specimen_sink(specimen_source<int>()); }

void generic_taint_bad() { specimen_sink(control_source()); }

} // namespace nested_template_digest

// A literal spelling and a digest stay apart: the struct below is named like
// the digest of NtdLong<Leaf>'s own list, and the lists naming one or the other
// get different names, both when they keep their spelling (NtdHolder<..., int>)
// and when they are composed (NtdHolder<..., P2>, long because of P2).
struct VeryLongNameSoThatTheTemplateArgumentListIsSurelyHashed {};
using Leaf = VeryLongNameSoThatTheTemplateArgumentListIsSurelyHashed;
template <class>
struct NtdLong {};
struct b0dc05c476fb8568 {};
template <class A, class B>
struct NtdPair {};
using P0 = NtdPair<Leaf, Leaf>;
using P1 = NtdPair<P0, P0>;
using P2 = NtdPair<P1, P1>;

struct NtdBase {
  virtual int value() { return 0; }
  virtual ~NtdBase() {}
};

template <class T>
int ntd_kind();
template <>
int ntd_kind<NtdLong<Leaf>>() {
  return 1;
}
template <>
int ntd_kind<NtdLong<b0dc05c476fb8568>>() {
  return 0;
}

template <class T, class Pad>
struct NtdHolder {
  struct Inner : NtdBase {
    int value() override { return ntd_kind<T>(); }
  };
};

// the literal one is instantiated first for the spelled lists ...
NtdBase* ntd_make_spelled_literal() {
  return new NtdHolder<NtdLong<b0dc05c476fb8568>, int>::Inner;
}
NtdBase* ntd_make_spelled_digest() {
  return new NtdHolder<NtdLong<Leaf>, int>::Inner;
}
// ... second for the composed lists with P2 ...
NtdBase* ntd_make_composed_digest() {
  return new NtdHolder<NtdLong<Leaf>, P2>::Inner;
}
NtdBase* ntd_make_composed_literal() {
  return new NtdHolder<NtdLong<b0dc05c476fb8568>, P2>::Inner;
}
// ... and first again for the composed lists with NtdPair<P2, Leaf>
NtdBase* ntd_make_composed_literal_first() {
  return new NtdHolder<NtdLong<b0dc05c476fb8568>, NtdPair<P2, Leaf>>::Inner;
}
NtdBase* ntd_make_composed_digest_second() {
  return new NtdHolder<NtdLong<Leaf>, NtdPair<P2, Leaf>>::Inner;
}

int ntd_direct_null_bad() {
  int* p = nullptr;
  return *p;
}

int ntd_spelled_digest_bad() {
  NtdBase* b = ntd_make_spelled_digest();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int ntd_spelled_literal_ok() {
  NtdBase* b = ntd_make_spelled_literal();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int ntd_composed_digest_bad() {
  NtdBase* b = ntd_make_composed_digest();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int ntd_composed_literal_ok() {
  NtdBase* b = ntd_make_composed_literal();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int ntd_composed_digest_second_bad() {
  NtdBase* b = ntd_make_composed_digest_second();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int ntd_composed_literal_first_ok() {
  NtdBase* b = ntd_make_composed_literal_first();
  int v = b->value();
  delete b;
  if (v == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// An explicitly instantiated specialization prints its arguments as written
// (NtdInstantiated<P2>), so the list naming it keeps that short spelling and
// the taint configuration names the source by it (.inferconfig); the generic
// control is generic_taint_bad above.
template <class T>
struct NtdInstantiated {};
extern template struct NtdInstantiated<P2>;

template <class T>
int ntd_instantiated_source() {
  return 1;
}

void ntd_instantiated_taint_bad() {
  int n = ntd_instantiated_source<NtdInstantiated<P2>>();
  nested_template_digest::specimen_sink(n);
}

void ntd_instantiated_other_specialization_ok() {
  int n = ntd_instantiated_source<NtdInstantiated<int>>();
  nested_template_digest::specimen_sink(n);
}
