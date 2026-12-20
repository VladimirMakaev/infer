/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each instantiation of a template gets its own answer: the locals forgiven in
// one instantiation are the reads that instantiation discards, and nothing of
// it reaches another instantiation. An `if consteval` (a C++23 construct,
// accepted here as an extension) keeps its own handling.

namespace discarded_branch_instantiations {

void consume(int);

// each instantiation discards one read and keeps the other: <true> forgives
// `u` and reads `v`, <false> forgives `v` and reads `u`
template <bool B>
void instantiations_differ_ok(int* p) {
  int v = p[0];
  int u = p[1];
  if constexpr (B) {
    consume(v);
  } else {
    consume(u);
  }
}

// the same shape: the later store of the local that an instantiation reads
// stays reported in that instantiation, <true> for `v` and <false> for `u`
// (stores of 0 are not reported, so the forgiven initializers show nothing)
template <bool B>
void instantiations_differ_bad(int* p) {
  int v = 0;
  int u = 0;
  if constexpr (B) {
    consume(v);
    v = p[0];
  } else {
    consume(u);
    u = p[1];
  }
}

template void instantiations_differ_ok<false>(int*);
template void instantiations_differ_ok<true>(int*);
template void instantiations_differ_bad<false>(int*);
template void instantiations_differ_bad<true>(int*);

// `value` is read only by the branch taken in constant evaluation, which a
// call at run time does not take
constexpr int consteval_read_ok(int x) {
  int value = x * 2;
  if consteval {
    return value;
  }
  return 0;
}

// the same in an instantiation
template <bool B>
constexpr int consteval_read_in_template_ok(int x) {
  int value = x * 2;
  if consteval {
    return value;
  }
  return 0;
}
template int consteval_read_in_template_ok<false>(int);

// `dead` is named nowhere, next to an `if consteval`
constexpr int consteval_dead_bad(int x) {
  int dead = x * 3;
  if consteval {
    return x;
  }
  return 0;
}

int use_consteval(int x) { return consteval_read_ok(x) + consteval_dead_bad(x); }

} // namespace discarded_branch_instantiations
