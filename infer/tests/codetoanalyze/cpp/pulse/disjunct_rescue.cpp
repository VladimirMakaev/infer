/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A caller copies, then calls one helper of disjunct_rescue_helpers.cpp 24 times. Every call adds a
// stopped path, which is carried to the exit and counts towards the disjunct limit (20). When the
// helper's stop is an abort, the kept disjuncts end up all stopped, and without the rescue (one
// live disjunct kept beyond the limit) the rest of the caller was never analysed: the copies were
// not reported. Helpers whose stop is an exception, and an unknown helper, keep a live path: the
// controls are reported with or without the rescue.

#include <string>

namespace disjunct_rescue {

struct Env;

int step_throw(Env* env);
int step_return_first(Env* env);
int step_abort(Env* env);
int step_two_exits(Env* env);
int step_raii(Env* env);
int opaque_step(Env* env); // defined nowhere
std::string text(Env* env, const char* key); // defined nowhere

#define REP8(x) x x x x x x x x
#define REP24(x) REP8(x) REP8(x) REP8(x)

struct Pair {
  Pair(long key, std::string first, std::string second); // defined nowhere
  long key_;
  std::string first_;
  std::string second_;
};

// a by-value parameter copied into a member, then the calls
#define FIELD_CASE(S, F)              \
  struct S {                          \
    S(Env* env, std::string token);   \
    std::string token_;               \
    int a_;                           \
  };                                  \
  S::S(Env* env, std::string token) { \
    token_ = token;                   \
    a_ = 0;                           \
    REP24(a_ += F(env);)              \
  }

// locals copied into the returned object after the calls
#define PAIR_CASE(P, F)                       \
  Pair P(Env* env) {                          \
    std::string first = text(env, "first");   \
    std::string second = text(env, "second"); \
    long key = 0;                             \
    REP24(key += F(env);)                     \
    return Pair(key, first, second);          \
  }

FIELD_CASE(field_after_throwing_helper_bad, step_throw)
FIELD_CASE(field_after_return_first_helper_bad, step_return_first)
FIELD_CASE(field_after_aborting_helper_bad, step_abort)
FIELD_CASE(field_after_two_exit_helper_bad, step_two_exits)
FIELD_CASE(field_after_raii_helper_bad, step_raii)
FIELD_CASE(field_after_unknown_helper_bad, opaque_step)

PAIR_CASE(pair_after_throwing_helper_bad, step_throw)
PAIR_CASE(pair_after_return_first_helper_bad, step_return_first)
PAIR_CASE(pair_after_aborting_helper_bad, step_abort)
PAIR_CASE(pair_after_two_exit_helper_bad, step_two_exits)
PAIR_CASE(pair_after_raii_helper_bad, step_raii)
PAIR_CASE(pair_after_unknown_helper_bad, opaque_step)

} // namespace disjunct_rescue
