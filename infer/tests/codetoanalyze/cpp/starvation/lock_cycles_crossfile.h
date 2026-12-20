/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <mutex>

// PENDING (see lock_cycles.PACKAGE.md): a three-lock cycle whose steps live in two files. The
// per-file analysis compares only the procedures of one file, so even a cycle search would not
// see this one; the whole-program mode would.
namespace lock_cycles_crossfile {

extern std::mutex cross_a, cross_b, cross_c;

void work();

void FN_cross_a_then_b_bad();
void FN_cross_b_then_c_bad();
void FN_cross_c_then_a_bad();

} // namespace lock_cycles_crossfile
