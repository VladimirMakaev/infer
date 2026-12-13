/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Helpers for disjunct_rescue.cpp: each returns on one path and stops on another (a pending
// exception that is thrown, a failed check that aborts, a throwing RAII constructor). They are
// defined in this unit, so a caller in the other unit applies their summaries.

#include <cstdlib>
#include <stdexcept>

namespace disjunct_rescue {

struct Env;

bool env_pending(Env* env);
void env_clear(Env* env);
int env_call(Env* env, const char* name);

// the stop comes first in the body
int step_throw(Env* env) {
  int r = env_call(env, "x");
  if (env_pending(env)) {
    env_clear(env);
    throw std::runtime_error("pending");
  }
  return r;
}

// the return comes first in the body
int step_return_first(Env* env) {
  int r = env_call(env, "x");
  if (!env_pending(env)) {
    return r;
  }
  env_clear(env);
  throw std::runtime_error("pending");
}

int step_abort(Env* env) {
  int r = env_call(env, "x");
  if (env_pending(env)) {
    abort();
  }
  return r;
}

int step_two_exits(Env* env) {
  int r = env_call(env, "x");
  if (env_pending(env)) {
    throw std::runtime_error("pending");
  }
  if (r < 0) {
    abort();
  }
  return r;
}

struct Chars {
  explicit Chars(Env* env);
  ~Chars();
  Env* env_;
};

Chars::Chars(Env* env) : env_(env) {
  if (env_pending(env)) {
    env_clear(env);
    throw std::runtime_error("pending");
  }
}

Chars::~Chars() { env_clear(env_); }

int step_raii(Env* env) {
  Chars chars(env);
  return env_call(env, "x");
}

} // namespace disjunct_rescue
