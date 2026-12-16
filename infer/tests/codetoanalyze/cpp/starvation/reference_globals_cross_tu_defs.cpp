/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#define REFERENCE_GLOBALS_CROSS_TU_OWN_MUTEX defs_own_mutex
#include "reference_globals_cross_tu.h"

// The definitions, and so the initialisers that bind the references, for the locks taken in
// reference_globals_cross_tu.cpp. Nothing here takes a lock but the two controls at the end.

namespace reference_globals_cross_tu {

std::mutex ref_mutex_1;
std::mutex ref_mutex_2;
std::mutex& ref_to_mutex_2 = ref_mutex_2;

std::mutex self_ref_mutex;
std::mutex& ref_to_self_ref_mutex = self_ref_mutex;

std::mutex chained_mutex_1;
std::mutex chained_mutex_2;
std::mutex& ref_to_chained_2 = chained_mutex_2;

std::mutex member_mutex_1;
std::mutex member_mutex_2;
std::mutex& HasAStaticReference::member_ref = member_mutex_2;

std::mutex block_local_mutex_1;
std::mutex block_local_mutex_2;
std::mutex& ref_to_block_local_2 = block_local_mutex_2;

std::mutex distinct_mutex_1;
std::mutex distinct_mutex_2;
std::mutex& ref_to_distinct_1 = distinct_mutex_1;
std::mutex& ref_to_distinct_2 = distinct_mutex_2;

// a mutex private to THIS file; the lock-site file has its own of the same name
static std::mutex file_static;
std::mutex file_static_other;
std::mutex& ref_to_defs_file_static = file_static;

std::mutex pointer_mediated_target;
std::mutex pointer_mediated_other;
std::mutex* pointer_mediated_ptr = &pointer_mediated_target;
std::mutex& pointer_mediated_ref = *pointer_mediated_ptr;

std::mutex plain_mutex_1;
std::mutex plain_mutex_2;

// a reference of the same name as the lock-site file's static one, and a different variable
std::mutex redecl_other;
std::mutex& redecl_ref = redecl_other;

std::mutex site_own_mutex;
std::mutex defs_own_mutex;

std::mutex v1_mutex;
std::mutex v2_mutex;

std::mutex collision_peer_mutex;
namespace static_collision {
inline namespace v2 {
std::mutex& alias = collision_peer_mutex;
}
} // namespace static_collision

std::mutex partial_first_mutex;
std::mutex& partial::v1::alias = partial_first_mutex;

// this file's own header_local_mutex; the references to the targets follow their definitions
std::mutex& ref_to_header_local = header_local_mutex;

thread_local std::mutex tls_mutex;
thread_local std::mutex& tls_alias = tls_mutex;
std::mutex tls_shared_mutex;

std::mutex actual_mutex_1;
std::mutex actual_mutex_2;
std::mutex& ref_to_actual_mutex_2 = actual_mutex_2;

// the int stored to by the lock-site file's exact::v1::alias initialiser
namespace exact {
inline namespace v2 {
int alias;
}
} // namespace exact

int y;

} // namespace reference_globals_cross_tu

#define REFERENCE_GLOBALS_CROSS_TU_VERSION v2
#define REFERENCE_GLOBALS_CROSS_TU_VERSION_MUTEX v2_mutex
#include "reference_globals_cross_tu_versioned.h"

namespace reference_globals_cross_tu {

// the second sibling of each pair of targets, defined just above
std::mutex& ref_to_v2_target = targets::v2::target;
std::mutex& ref_to_v2_reversed_target = targets_reversed::v2::target;

// FALSE-MERGE CONTROLS, the mirror images of the lock-site file's, in the same lock order:
// per_file_ref here is this file's own, bound to defs_own_mutex, and versions::v2::versioned_ref
// is bound to v2_mutex
void per_file_ref_then_site_own_ok() {
  std::lock_guard<std::mutex> lock1(per_file_ref);
  std::lock_guard<std::mutex> lock2(site_own_mutex);
  y++;
}

void v2_ref_then_v1_mutex_ok() {
  std::lock_guard<std::mutex> lock1(versions::v2::versioned_ref);
  std::lock_guard<std::mutex> lock2(v1_mutex);
  y++;
}

} // namespace reference_globals_cross_tu
