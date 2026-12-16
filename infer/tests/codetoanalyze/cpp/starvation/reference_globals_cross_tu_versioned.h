/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Defines the versioned_ref of inline namespace REFERENCE_GLOBALS_CROSS_TU_VERSION, bound to
// REFERENCE_GLOBALS_CROSS_TU_VERSION_MUTEX, and the targets of that inline namespace: each file
// defines both macros and includes this once. The definitions belong in the two .cpp files, but
// each pair's initialisers get one procedure name, and the tests reject a name that two of their
// source files define unless an include defines it.

namespace reference_globals_cross_tu {
std::mutex& versions::REFERENCE_GLOBALS_CROSS_TU_VERSION::versioned_ref =
    REFERENCE_GLOBALS_CROSS_TU_VERSION_MUTEX;
std::mutex targets::REFERENCE_GLOBALS_CROSS_TU_VERSION::target;
std::mutex targets_reversed::REFERENCE_GLOBALS_CROSS_TU_VERSION::target;
} // namespace reference_globals_cross_tu
