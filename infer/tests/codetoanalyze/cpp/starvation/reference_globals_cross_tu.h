/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// Declarations, except the anonymous-namespace definitions. Unless a comment below says otherwise,
// every object and every reference declared here is DEFINED, and every reference BOUND, in
// reference_globals_cross_tu_defs.cpp, while the locks are taken in reference_globals_cross_tu.cpp,
// which sees only these declarations.

namespace reference_globals_cross_tu {

extern std::mutex ref_mutex_1;
extern std::mutex ref_mutex_2;
extern std::mutex& ref_to_mutex_2;

extern std::mutex self_ref_mutex;
extern std::mutex& ref_to_self_ref_mutex;

extern std::mutex chained_mutex_1;
extern std::mutex chained_mutex_2;
extern std::mutex& ref_to_chained_2;

struct HasAStaticReference {
  static std::mutex& member_ref;
};
extern std::mutex member_mutex_1;
extern std::mutex member_mutex_2;

extern std::mutex block_local_mutex_1;
extern std::mutex block_local_mutex_2;
extern std::mutex& ref_to_block_local_2;

extern std::mutex distinct_mutex_1;
extern std::mutex distinct_mutex_2;
extern std::mutex& ref_to_distinct_1;
extern std::mutex& ref_to_distinct_2;

extern std::mutex file_static_other;
extern std::mutex& ref_to_defs_file_static;

extern std::mutex pointer_mediated_target;
extern std::mutex pointer_mediated_other;
extern std::mutex& pointer_mediated_ref;

extern std::mutex plain_mutex_1;
extern std::mutex plain_mutex_2;

// Not `redecl_ref` itself: the lock-site file has a static reference of that name, which a
// declaration here would conflict with.
extern std::mutex redecl_other;

// An anonymous namespace written in a header is a different namespace in every file that
// includes it, under one printed name, so each file defines its OWN per_file_ref here, bound to
// the mutex named by the macro it defines before including this header.
extern std::mutex site_own_mutex;
extern std::mutex defs_own_mutex;
namespace {
std::mutex& per_file_ref = REFERENCE_GLOBALS_CROSS_TU_OWN_MUTEX;
}

// Two different variables, both printed as versions::versioned_ref since inline namespaces are
// left out of the name: the lock-site file defines the first and the other file the second, each
// through reference_globals_cross_tu_versioned.h.
namespace versions {
inline namespace v1 {
extern std::mutex& versioned_ref;
}
inline namespace v2 {
extern std::mutex& versioned_ref;
}
} // namespace versions
extern std::mutex v1_mutex;
extern std::mutex v2_mutex;

// A static in one inline namespace and an extern reference in its sibling, which print alike; the
// lock-site file defines the static and collision_own_mutex, the other file the extern reference.
extern std::mutex collision_own_mutex;
extern std::mutex collision_peer_mutex;

// Inline siblings of which the other file defines only the first: the second, used at the lock,
// is defined in no file the analysis sees, as for a library.
namespace partial {
inline namespace v1 {
extern std::mutex& alias;
}
inline namespace v2 {
extern std::mutex& alias;
}
} // namespace partial
extern std::mutex partial_first_mutex;

// References bound in the other file to a mutex that a lock-site name cannot denote: that file's
// own anonymous-namespace mutex, and, in two namespaces, the second of two inline-sibling mutexes
// printed alike, each defined in its own file.
namespace {
std::mutex header_local_mutex;
}
extern std::mutex& ref_to_header_local;
namespace targets {
inline namespace v1 {
extern std::mutex target;
}
inline namespace v2 {
extern std::mutex target;
}
} // namespace targets
extern std::mutex& ref_to_v2_target;
namespace targets_reversed {
inline namespace v1 {
extern std::mutex target;
}
inline namespace v2 {
extern std::mutex target;
}
} // namespace targets_reversed
extern std::mutex& ref_to_v2_reversed_target;

// thread-local: every thread has its own tls_mutex, which tls_alias names in that thread
extern thread_local std::mutex tls_mutex;
extern thread_local std::mutex& tls_alias;
extern std::mutex tls_shared_mutex;

// a reference passed to a procedure that locks its parameters
extern std::mutex actual_mutex_1;
extern std::mutex actual_mutex_2;
extern std::mutex& ref_to_actual_mutex_2;

} // namespace reference_globals_cross_tu
