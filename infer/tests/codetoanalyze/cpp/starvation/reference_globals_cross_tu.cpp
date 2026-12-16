/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#define REFERENCE_GLOBALS_CROSS_TU_OWN_MUTEX site_own_mutex
#include "reference_globals_cross_tu.h"

// reference_globals.cpp with the references declared `extern` here and bound in another file,
// reference_globals_cross_tu_defs.cpp, which is how a reference global shared through a header
// is usually written. A global declared `extern` carries no translation unit while its definition
// carries the defining file, so the binding in the initialiser was looked up under a variable it
// was never stored to and every lock below stayed the reference's own.
//
// As in reference_globals.cpp, every pair gets its own mutexes so that no two rows merge.

namespace reference_globals_cross_tu {

int x;

// deadlock between ref_1_then_alias_2_bad() and plain_2_then_1_bad()
void ref_1_then_alias_2_bad() {
  std::lock_guard<std::mutex> lock1(ref_mutex_1);
  std::lock_guard<std::mutex> lock2(ref_to_mutex_2);
  x++;
}

void plain_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(ref_mutex_2);
  std::lock_guard<std::mutex> lock1(ref_mutex_1);
  x--;
}

// a self deadlock depends on lock identity alone
void self_deadlock_through_reference_bad() {
  std::lock_guard<std::mutex> lock(self_ref_mutex);
  ref_to_self_ref_mutex.lock();
  x++;
  ref_to_self_ref_mutex.unlock();
}

// A chain that crosses files: this reference is bound HERE, to a reference bound in the other
// file, so the second link is the cross-file one.
std::mutex& ref_to_ref_to_chained_2 = ref_to_chained_2;

void chained_1_then_alias_2_bad() {
  std::lock_guard<std::mutex> lock1(chained_mutex_1);
  std::lock_guard<std::mutex> lock2(ref_to_ref_to_chained_2);
  x++;
}

void chained_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(chained_mutex_2);
  std::lock_guard<std::mutex> lock1(chained_mutex_1);
  x--;
}

// a static data member reference, defined out of line in the other file
void member_1_then_alias_2_bad() {
  std::lock_guard<std::mutex> lock1(member_mutex_1);
  std::lock_guard<std::mutex> lock2(HasAStaticReference::member_ref);
  x++;
}

void member_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(member_mutex_2);
  std::lock_guard<std::mutex> lock1(member_mutex_1);
  x--;
}

// a block-local reference bound to a reference global bound in the other file
void block_local_1_then_alias_2_bad() {
  std::lock_guard<std::mutex> lock1(block_local_mutex_1);
  std::mutex& local_ref = ref_to_block_local_2;
  std::lock_guard<std::mutex> lock2(local_ref);
  x++;
}

void block_local_plain_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(block_local_mutex_2);
  std::lock_guard<std::mutex> lock1(block_local_mutex_1);
  x--;
}

// OVER-RESOLUTION CONTROL: two references to two different mutexes held at once would read as a
// self deadlock if resolving merged them
void lock_two_distinct_through_references_ok() {
  std::lock_guard<std::mutex> lock1(ref_to_distinct_1);
  std::lock_guard<std::mutex> lock2(ref_to_distinct_2);
  x++;
}

// FALSE-MERGE CONTROL. This file's own static mutex has the same name as the other file's static
// mutex that ref_to_defs_file_static is bound to, and they are two objects. A static global is
// told apart by its file, so the two orders below are on different mutexes and are no inversion.
static std::mutex file_static;

void other_then_defs_file_static_ok() {
  std::lock_guard<std::mutex> lock1(file_static_other);
  std::lock_guard<std::mutex> lock2(ref_to_defs_file_static);
  x++;
}

void own_file_static_then_other_ok() {
  std::lock_guard<std::mutex> lock2(file_static);
  std::lock_guard<std::mutex> lock1(file_static_other);
  x--;
}

// NOT resolved by design, as in reference_globals.cpp: the reference is bound by reading a
// pointer global, and what that pointer held when the initialiser ran is not settled.
void FN_pointer_mediated_ref_1_then_2_bad() {
  std::lock_guard<std::mutex> lock1(pointer_mediated_other);
  std::lock_guard<std::mutex> lock2(pointer_mediated_ref);
  x++;
}

void FN_pointer_mediated_referent_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(pointer_mediated_target);
  std::lock_guard<std::mutex> lock1(pointer_mediated_other);
  x--;
}

// TRUE-POSITIVE CONTROL: the same mutexes declared `extern` and locked directly already met
// across files before references were resolved there
void extern_plain_1_then_2_bad() {
  std::lock_guard<std::mutex> lock1(plain_mutex_1);
  std::lock_guard<std::mutex> lock2(plain_mutex_2);
  x++;
}

void extern_plain_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(plain_mutex_2);
  std::lock_guard<std::mutex> lock1(plain_mutex_1);
  x--;
}

// An `extern` redeclaration of a `static` reference keeps the internal linkage: it names this
// file's static, not the other file's reference of the same name, which is bound to redecl_other.
static std::mutex redecl_own;
static std::mutex& redecl_ref = redecl_own;
extern std::mutex& redecl_ref;

// FALSE-MERGE CONTROL: reading the other file's binding would make this a self deadlock
void redecl_own_then_other_ok() {
  std::lock_guard<std::mutex> lock1(redecl_ref);
  std::lock_guard<std::mutex> lock2(redecl_other);
  x++;
}

// what the redeclaration names is the static's referent, so taking that again is a self deadlock
void redecl_self_deadlock_bad() {
  std::lock_guard<std::mutex> lock1(redecl_ref);
  std::lock_guard<std::mutex> lock2(redecl_own);
  x++;
}

// FALSE-MERGE CONTROL: this per_file_ref is this file's own, bound to site_own_mutex. The other
// file's has the same printed name and is bound to defs_own_mutex, and taking its binding here
// would make this a self deadlock. The other file holds the mirror image of this control, taking
// the same two mutexes in the same order.
void defs_own_then_per_file_ref_ok() {
  std::lock_guard<std::mutex> lock1(defs_own_mutex);
  std::lock_guard<std::mutex> lock2(per_file_ref);
  x++;
}

// FALSE-MERGE CONTROLS: versions::v1::versioned_ref, bound below to v1_mutex, and the other
// file's versions::v2::versioned_ref, bound to v2_mutex, have one printed name. Taking the v2
// binding for v1 would make each of these a self deadlock; the other file holds the mirror image,
// taking the same two mutexes in the same order.
//
// Before the definition the use is of the declaration, as for any `extern` reference, yet this
// file defines a variable of that name itself, so which one is meant cannot be read off the name.
void v2_mutex_then_v1_ref_before_definition_ok() {
  std::lock_guard<std::mutex> lock1(v2_mutex);
  std::lock_guard<std::mutex> lock2(versions::v1::versioned_ref);
  x++;
}

} // namespace reference_globals_cross_tu

#define REFERENCE_GLOBALS_CROSS_TU_VERSION v1
#define REFERENCE_GLOBALS_CROSS_TU_VERSION_MUTEX v1_mutex
#include "reference_globals_cross_tu_versioned.h"

namespace reference_globals_cross_tu {

void v2_mutex_then_v1_ref_after_definition_ok() {
  std::lock_guard<std::mutex> lock1(v2_mutex);
  std::lock_guard<std::mutex> lock2(versions::v1::versioned_ref);
  x--;
}

// FALSE-MERGE CONTROL: the static here is the first sibling's alias, bound to collision_own_mutex;
// the alias used is the second sibling's, declared `extern` and bound in the other file to
// collision_peer_mutex. Taking the static for it would make this a self deadlock.
std::mutex collision_own_mutex;
namespace static_collision {
inline namespace v1 {
static std::mutex& alias = collision_own_mutex;
}
inline namespace v2 {
extern std::mutex& alias;
}
} // namespace static_collision

void own_then_sibling_of_static_ok() {
  std::lock_guard<std::mutex> lock1(collision_own_mutex);
  std::lock_guard<std::mutex> lock2(static_collision::v2::alias);
  x++;
}

// FALSE-MERGE CONTROL: partial::v2::alias has no definition in sight; the one initialiser of that
// printed name binds partial::v1::alias, and taking it here would make this a self deadlock
void first_then_uncaptured_sibling_ok() {
  std::lock_guard<std::mutex> lock1(partial_first_mutex);
  std::lock_guard<std::mutex> lock2(partial::v2::alias);
  x++;
}

// FALSE-MERGE CONTROLS on the referent: each reference is resolved correctly in the other file,
// but its mutex is one a name here denotes differently -- this file's own header_local_mutex, and
// targets::v1::target, defined here and printed like the targets::v2::target bound -- so locking
// it under that name would make each of these a self deadlock, whichever is locked first. The
// reversed order uses a pair of its own, as the same two mutexes in both orders invert for real.
void header_local_then_ref_ok() {
  std::lock_guard<std::mutex> lock1(header_local_mutex);
  std::lock_guard<std::mutex> lock2(ref_to_header_local);
  x++;
}

void v1_target_then_ref_to_v2_target_ok() {
  std::lock_guard<std::mutex> lock1(targets::v1::target);
  std::lock_guard<std::mutex> lock2(ref_to_v2_target);
  x++;
}

void reversed_ref_then_v1_target_ok() {
  std::lock_guard<std::mutex> lock1(ref_to_v2_reversed_target);
  std::lock_guard<std::mutex> lock2(targets_reversed::v1::target);
  x++;
}

// FALSE-MERGE CONTROLS on thread-local instances: tls_alias names the running thread's own
// tls_mutex, so two threads running these two cannot wait on each other through it
void tls_alias_then_shared_ok() {
  std::lock_guard<std::mutex> lock1(tls_alias);
  std::lock_guard<std::mutex> lock2(tls_shared_mutex);
  x++;
}

void shared_then_tls_mutex_ok() {
  std::lock_guard<std::mutex> lock1(tls_shared_mutex);
  std::lock_guard<std::mutex> lock2(tls_mutex);
  x++;
}

// a double acquisition by one thread of its own thread-local mutex is still reported
void tls_mutex_twice_bad() {
  std::lock_guard<std::mutex> lock(tls_mutex);
  tls_mutex.lock();
  x++;
  tls_mutex.unlock();
}

// FN: tls_alias is that same mutex in the same thread, but no thread-local reference is resolved
// across files, since lock addresses do not tell one thread's instance from another's
void FN_tls_alias_then_tls_mutex_bad() {
  std::lock_guard<std::mutex> lock1(tls_alias);
  std::lock_guard<std::mutex> lock2(tls_mutex);
  x++;
}

// the inversion holds when the reference is passed to a procedure that locks it, as when locked
// directly: deadlock between actual_1_then_alias_2_bad() and actual_2_then_1_bad()
void lock_in_order(std::mutex& first, std::mutex& second) {
  std::lock_guard<std::mutex> lock1(first);
  std::lock_guard<std::mutex> lock2(second);
  x++;
}

void actual_1_then_alias_2_bad() { lock_in_order(actual_mutex_1, ref_to_actual_mutex_2); }

void actual_2_then_1_bad() {
  std::lock_guard<std::mutex> lock2(actual_mutex_2);
  std::lock_guard<std::mutex> lock1(actual_mutex_1);
  x--;
}

// an initialiser storing to two variables printed alike, v1's reference and v2's int, binds the
// reference exactly as when it stores to it alone: a double acquisition through it is reported
std::mutex exact_mutex;
namespace exact {
inline namespace v2 {
extern int alias;
}
inline namespace v1 {
std::mutex& alias = (v2::alias = 1, exact_mutex);
}
} // namespace exact

void exact_mutex_then_v1_alias_bad() {
  std::lock_guard<std::mutex> lock1(exact_mutex);
  std::lock_guard<std::mutex> lock2(exact::v1::alias);
  x++;
}

} // namespace reference_globals_cross_tu
