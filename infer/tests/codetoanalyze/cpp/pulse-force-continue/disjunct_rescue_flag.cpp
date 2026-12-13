/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

namespace disjunct_rescue_flag {

int unknown_bool();
void read_size(unsigned long n);

// stops when tag is k
int step(int tag, int k) {
  if (tag == k) {
    abort();
  }
  return k;
}

#define STEPS4(k)   \
  step(tag, k);     \
  step(tag, k + 1); \
  step(tag, k + 2); \
  step(tag, k + 3);
#define STEPS20 STEPS4(3) STEPS4(7) STEPS4(11) STEPS4(15) STEPS4(19)

// The limit keeps the 20 stops and drops only the return, which is kept beyond the limit. The
// summary still records that a disjunct was dropped.
int return_after_20_stops(int tag) {
  STEPS20
  return 10;
}

// One more stop: the limit drops a stop too.
int return_after_21_stops(int tag) {
  STEPS20
  step(tag, 23);
  return 10;
}

// Tag 1 rules out every stop, so only the return applies. The summary is partial, so
// force-continue treats the call as unknown and the null q is dereferenced after the join.
void join_after_rescue_only_summary_bad() {
  int a = 0;
  int* q = &a;
  if (unknown_bool()) {
    return_after_20_stops(1);
    q = nullptr;
  }
  *q = 1;
}

// control: the summary also drops a stop
void join_after_partial_summary_bad() {
  int a = 0;
  int* q = &a;
  if (unknown_bool()) {
    return_after_21_stops(1);
    q = nullptr;
  }
  *q = 1;
}

// The copy is never needed and its scope ends only in abort(). The rescued return goes at the
// join but is not recorded as a dropped disjunct, so the copy is still reported.
void copy_then_join_then_abort_bad(const std::string& s) {
  if (unknown_bool()) {
    std::string c = s;
    read_size(c.size());
    if (unknown_bool()) {
      return_after_20_stops(1);
    }
    abort();
  }
}

// control: the same without the call
void copy_then_abort_bad(const std::string& s) {
  if (unknown_bool()) {
    std::string c = s;
    read_size(c.size());
    if (unknown_bool()) {
      read_size(0);
    }
    abort();
  }
}

// on the tag == k path: writes null through a, reads through b, stops
void stop_k(int** a, int** b, int tag, int k) {
  if (tag == k) {
    *a = nullptr;
    **b = 1;
    abort();
  }
}

#define STOPS4(k)           \
  stop_k(a, b, tag, k);     \
  stop_k(a, b, tag, k + 1); \
  stop_k(a, b, tag, k + 2); \
  stop_k(a, b, tag, k + 3);
#define STOPS16 STOPS4(3) STOPS4(7) STOPS4(11) STOPS4(15)

// control: 19 stops and the return fit in the limit
int return_after_19_alias_stops(int** a, int** b, int tag) {
  STOPS16
  stop_k(a, b, tag, 19);
  stop_k(a, b, tag, 20);
  stop_k(a, b, tag, 21);
  return 0;
}

int return_after_20_alias_stops(int** a, int** b, int tag) {
  STOPS16
  STOPS4(19)
  return 0;
}

int return_after_21_alias_stops(int** a, int** b, int tag) {
  STOPS16
  STOPS4(19)
  stop_k(a, b, tag, 23);
  return 0;
}

// a == b: no stop applies (each needs two distinct cells), but the return kept beyond the limit
// would; the callee is still specialized for the alias, which finds the null q
#define ALIAS_CALLER(name, callee) \
  void name(int tag) {             \
    int x = 0;                     \
    int* px = &x;                  \
    int* q = &x;                   \
    if (unknown_bool()) {          \
      callee(&px, &px, tag);       \
      q = nullptr;                 \
    }                              \
    *q = 1;                        \
  }

ALIAS_CALLER(alias_then_join_fitting_summary_bad, return_after_19_alias_stops)
ALIAS_CALLER(alias_then_join_rescue_only_summary_bad, return_after_20_alias_stops)
ALIAS_CALLER(alias_then_join_partial_summary_bad, return_after_21_alias_stops)

} // namespace disjunct_rescue_flag
