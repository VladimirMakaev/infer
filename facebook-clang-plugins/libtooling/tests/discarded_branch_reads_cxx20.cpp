/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// discarded_branch_reads lists `value` on the `if constexpr` of
// read_in_discarded_branch<false> (and not `unread` next to it) and of
// negated_parameter<true> only. Elsewhere the branch is not discarded, names
// the local without reading it first, cannot be shown to run, or the local is
// also named outside the branch.

void consume(int);

template <bool B>
int read_in_discarded_branch(int* p) {
  int value = *p;
  int unread = *p;
  if constexpr (B) {
    decltype(unread) other = value;
    consume(other);
  }
  return 0;
}

template <bool B>
int named_by_decltype(int* p) {
  int value = *p;
  if constexpr (B) {
    decltype(value) other = 0;
    consume(other);
  }
  return 0;
}

template <bool B>
int named_outside_branch(int* p) {
  int value = *p;
  decltype(value) copy = 0;
  if constexpr (B) {
    consume(value);
  }
  return copy;
}

template <bool B>
int overwritten(int* p) {
  int value = *p;
  if constexpr (B) {
    value = p[1];
    consume(value);
  }
  return 0;
}

template <bool B>
int read_under_condition(int* p, bool c) {
  int value = *p;
  if constexpr (B) {
    if (c) {
      consume(value);
    }
  }
  return 0;
}

template <bool B>
int call_before_branch(int* p) {
  int value = *p;
  consume(0);
  if constexpr (B) {
    consume(value);
  }
  return 0;
}

template <bool B>
int negated_parameter(int* p) {
  int value = *p;
  if constexpr (!B) {
    consume(value);
  }
  return 0;
}

template <bool B>
int condition_not_a_parameter(int* p) {
  int value = *p;
  if constexpr (B && sizeof(int) > 1) {
    consume(value);
  }
  return 0;
}

int instantiate(int* p) {
  return read_in_discarded_branch<false>(p) +
         read_in_discarded_branch<true>(p) + named_by_decltype<false>(p) +
         named_outside_branch<false>(p) + overwritten<false>(p) +
         read_under_condition<false>(p, true) +
         call_before_branch<false>(p) + negated_parameter<true>(p) +
         condition_not_a_parameter<false>(p);
}
