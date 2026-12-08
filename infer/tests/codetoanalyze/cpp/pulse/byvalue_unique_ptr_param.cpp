/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// no std::make_unique here: this file is also compiled with -std=c++11 by the pulse-11 case

#include <memory>
#include <utility>

namespace byvalue_unique_ptr_param {

struct Thing {
  int v;
};

// A by-value std::unique_ptr parameter is an object of its own, destroyed when the call ends:
// whatever it still owns then is deleted, whatever the callee did or did not do with it.
void let_die(std::unique_ptr<Thing> p) {}

int read_then_let_die(std::unique_ptr<Thing> p) { return p->v; }

int return_early(std::unique_ptr<Thing> p, bool b) {
  if (b) {
    return 0;
  }
  return p->v;
}

void let_die_temporary_ok() { let_die(std::unique_ptr<Thing>(new Thing())); }

void let_die_moved_local_ok() {
  std::unique_ptr<Thing> t(new Thing());
  let_die(std::move(t));
}

int read_then_let_die_ok() {
  std::unique_ptr<Thing> t(new Thing());
  return read_then_let_die(std::move(t));
}

int return_early_ok(bool b) {
  return return_early(std::unique_ptr<Thing>(new Thing()), b);
}

void lambda_let_die_ok() {
  auto f = [](std::unique_ptr<Thing> p) {};
  f(std::unique_ptr<Thing>(new Thing()));
}

// A callee that hands the pointer on leaves its parameter empty, so destroying the parameter
// deletes nothing and the new owner can still use the object.
std::unique_ptr<Thing> pass_on(std::unique_ptr<Thing> p) { return p; }

int pass_on_ok() {
  std::unique_ptr<Thing> t = pass_on(std::unique_ptr<Thing>(new Thing()));
  return t->v;
}

std::unique_ptr<Thing> global_thing;

void keep_in_global(std::unique_ptr<Thing> p) { global_thing = std::move(p); }

int keep_in_global_then_use_ok() {
  Thing* raw = new Thing();
  keep_in_global(std::unique_ptr<Thing>(raw));
  return raw->v;
}

struct Holder {
  std::unique_ptr<Thing> owned;
  explicit Holder(std::unique_ptr<Thing> p) : owned(std::move(p)) {}
  void replace(std::unique_ptr<Thing> p) { owned = std::move(p); }
};

int holder_ok() {
  Holder h(std::unique_ptr<Thing>(new Thing()));
  h.replace(std::unique_ptr<Thing>(new Thing()));
  return h.owned->v;
}

// ------------------------- true-positive controls -------------------------

// the callee releases the pointer out of its parameter and never frees it
int release_param(std::unique_ptr<Thing> p) {
  Thing* raw = p.release();
  return raw->v;
}

int release_in_callee_bad() {
  return release_param(std::unique_ptr<Thing>(new Thing()));
}

// the parameter object of let_die deleted the Thing when the call ended
int use_after_let_die_bad() {
  Thing* raw = new Thing();
  let_die(std::unique_ptr<Thing>(raw));
  return raw->v;
}

// a null unique_ptr handed through a forwarding callee into one that dereferences it
int forward_param(std::unique_ptr<Thing> q) {
  return read_then_let_die(std::move(q));
}

int forward_null_bad() { return forward_param(std::unique_ptr<Thing>()); }

} // namespace byvalue_unique_ptr_param
