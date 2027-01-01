/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// A mutex MEMBER locked through a block-local or global reference: one bound to
// the object a pointer global points to, or one bound to a global object. Every
// case has its own type because deadlocks are reported once per lock field in a
// file, so a shared type would hide rows.

namespace reference_member_locks {

struct PointeeThenDirect {
  std::mutex mu;
  int n;
};
PointeeThenDirect pointee_then_direct_target;
PointeeThenDirect* pointee_then_direct = &pointee_then_direct_target;

void lock_pointee_then_direct_directly() {
  std::lock_guard<std::mutex> lock(pointee_then_direct->mu);
  pointee_then_direct->n++;
}

// Self deadlock: `r.mu` is `pointee_then_direct->mu`, and nothing assigns the
// pointer in between. FN: the reference is resolved as if it were bound to the
// pointer variable itself rather than to the object it points to, so its lock
// and the callee's direct lock get different names.
void FN_relock_pointee_ref_then_direct_bad() {
  PointeeThenDirect& r = *pointee_then_direct;
  std::lock_guard<std::mutex> lock(r.mu);
  lock_pointee_then_direct_directly();
}

struct ObjectThenDirect {
  std::mutex mu;
  int n;
};
ObjectThenDirect object_then_direct;

void lock_object_then_direct_directly() {
  std::lock_guard<std::mutex> lock(object_then_direct.mu);
  object_then_direct.n++;
}

// Self deadlock on `object_then_direct.mu`. FN: the resolved reference gets its
// address-of around the field access rather than under it, so its lock and the
// callee's direct lock get different names.
void FN_relock_object_ref_then_direct_bad() {
  ObjectThenDirect& r = object_then_direct;
  std::lock_guard<std::mutex> lock(r.mu);
  lock_object_then_direct_directly();
}

struct GlobalRefThenDirect {
  std::mutex mu;
  int n;
};
GlobalRefThenDirect global_ref_then_direct_target;
GlobalRefThenDirect& global_ref_then_direct = global_ref_then_direct_target;

void lock_global_ref_then_direct_target() {
  std::lock_guard<std::mutex> lock(global_ref_then_direct_target.mu);
  global_ref_then_direct_target.n++;
}

// The same through a reference-typed global. FN: the same misplaced address-of.
void FN_relock_global_ref_then_direct_bad() {
  std::lock_guard<std::mutex> lock(global_ref_then_direct.mu);
  lock_global_ref_then_direct_target();
}

struct SingleGuard {
  std::mutex mu;
  int n;
};
SingleGuard single_guard_target;
SingleGuard* single_guard = &single_guard_target;

// one acquisition through the reference is not a deadlock
void single_guard_through_pointee_ref_ok() {
  SingleGuard& r = *single_guard;
  std::lock_guard<std::mutex> lock(r.mu);
  r.n++;
}

struct CallThenGuard {
  std::mutex mu;
  int n;
};
CallThenGuard call_then_guard_target;
CallThenGuard* call_then_guard = &call_then_guard_target;

void lock_call_then_guard_through_ref() {
  CallThenGuard& r = *call_then_guard;
  std::lock_guard<std::mutex> lock(r.mu);
  r.n++;
}

// the callee has released the mutex before the guard takes it
void call_then_guard_through_pointee_ref_ok() {
  lock_call_then_guard_through_ref();
  CallThenGuard& r = *call_then_guard;
  std::lock_guard<std::mutex> lock(r.mu);
  r.n++;
}

struct PointeeThenRef {
  std::mutex mu;
  int n;
};
PointeeThenRef pointee_then_ref_target;
PointeeThenRef* pointee_then_ref = &pointee_then_ref_target;

void lock_pointee_then_ref_through_ref() {
  PointeeThenRef& r = *pointee_then_ref;
  std::lock_guard<std::mutex> lock(r.mu);
  r.n++;
}

// CONTROL for FN_relock_pointee_ref_then_direct_bad: the callee spells the
// mutex through a reference too, so both locks get the same name and the self
// deadlock is reported.
void relock_pointee_ref_then_ref_bad() {
  PointeeThenRef& r = *pointee_then_ref;
  std::lock_guard<std::mutex> lock(r.mu);
  lock_pointee_then_ref_through_ref();
}

struct ObjectThenRef {
  std::mutex mu;
  int n;
};
ObjectThenRef object_then_ref;

void lock_object_then_ref_through_ref() {
  ObjectThenRef& r = object_then_ref;
  std::lock_guard<std::mutex> lock(r.mu);
  r.n++;
}

// CONTROL for FN_relock_object_ref_then_direct_bad: the same spelling in the
// callee is reported
void relock_object_ref_then_ref_bad() {
  ObjectThenRef& r = object_then_ref;
  std::lock_guard<std::mutex> lock(r.mu);
  lock_object_then_ref_through_ref();
}

struct GlobalRefThenRef {
  std::mutex mu;
  int n;
};
GlobalRefThenRef global_ref_then_ref_target;
GlobalRefThenRef& global_ref_then_ref = global_ref_then_ref_target;

void lock_global_ref_then_ref_through_ref() {
  std::lock_guard<std::mutex> lock(global_ref_then_ref.mu);
  global_ref_then_ref.n++;
}

// CONTROL for FN_relock_global_ref_then_direct_bad: the same spelling in the
// callee is reported
void relock_global_ref_then_ref_bad() {
  std::lock_guard<std::mutex> lock(global_ref_then_ref.mu);
  lock_global_ref_then_ref_through_ref();
}

} // namespace reference_member_locks
