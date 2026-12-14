/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A template argument list that names a specialization whose own argument
// list is long (as L's is) is written with that specialization's digest. The
// Pack specializations in each group below are different types and must get
// different names.

template <class T>
struct Long {};
struct a_name_long_enough_for_its_list_to_be_a_digest {};
using L = Long<a_name_long_enough_for_its_list_to_be_a_digest>;

template <class... Ts>
struct Pack {};

// the qualifiers of each pointer layer
Pack<int, const L*> pointer_to_const;
Pack<int, L* const> const_pointer;
Pack<int, const L* const> const_pointer_to_const;
Pack<int, L*> pointer;

// reference kinds
Pack<const L&> lvalue_reference;
Pack<const L&&> rvalue_reference;

// declaration contexts
template <class T>
struct Parent {
  template <class U>
  struct Member {};
};
Pack<Parent<L>::Member<L>> member_of_parent_of_l;
Pack<Parent<int>::Member<L>> member_of_parent_of_int;

namespace other {
template <class T>
struct Long {};
} // namespace other
Pack<other::Long<a_name_long_enough_for_its_list_to_be_a_digest>> in_other;
Pack<L> in_global;

// a literal spelling and a digest: b0dc05c476fb8568 is the digest of the list
// <VeryLongNameSoThatTheTemplateArgumentListIsSurelyHashed>, so Long<Leaf> and
// Long<b0dc05c476fb8568> print the same text; the lists naming them keep their
// spelling with int and are composed with P2
struct VeryLongNameSoThatTheTemplateArgumentListIsSurelyHashed {};
struct b0dc05c476fb8568 {};
using Leaf = VeryLongNameSoThatTheTemplateArgumentListIsSurelyHashed;
template <class A, class B>
struct Pair {};
using P1 = Pair<Pair<Leaf, Leaf>, Pair<Leaf, Leaf>>;
using P2 = Pair<P1, P1>;
Pack<Long<Leaf>, int> spelled_digest;
Pack<Long<b0dc05c476fb8568>, int> spelled_literal;
Pack<Long<Leaf>, P2> composed_digest;
Pack<Long<b0dc05c476fb8568>, P2> composed_literal;
Pack<Parent<Leaf>::Member<Leaf>, P2> composed_member_of_digest;
Pack<Parent<b0dc05c476fb8568>::Member<Leaf>, P2> composed_member_of_literal;

// an explicitly instantiated specialization prints its arguments as written
// (Declared<P2>), so the lists naming it keep their spelling
template <class T>
struct Declared {};
extern template struct Declared<P2>;
template <class T>
struct Defined {};
template struct Defined<P2>;
Pack<Declared<P2>> explicitly_declared;
Pack<const Declared<P2>*> pointer_to_explicitly_declared;
Pack<Pair<Defined<P2>, int>> in_explicitly_defined;
