/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Only this file is analyzed (see changed_files.txt). Each caller below
// inherits a whole deadlock from a public method of pool.cpp that would report
// it, but this run reports nothing in pool.cpp, so the callers report it here.

#include "pool.h"

namespace changed_files {

void reset_bad(Pool* pool) { pool->restart(); }

// the callee holds the lock itself; its file is not analyzed either
void flush_bad(Pool* pool) { pool->flush(); }

int poll_bad(Link* link) { return link->state(); }

void toggle_bad(Link* link) { link->enable(); }

} // namespace changed_files
