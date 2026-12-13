/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each caller below inherits a whole deadlock from a public method that would
// report it, but the reports of that method's file are filtered out (see the
// Makefile), so the callers report the deadlocks here.

#include "pool.h"

namespace report_filters {

void reset_bad(Pool* pool) { pool->restart(); }

// the callee holds the lock itself
void flush_bad(Flusher* flusher) { flusher->flush(); }

// one of the two sides reports the inversion
void ab_bad(Gate* gate) { gate->ab(); }
void ba_bad(Gate* gate) { gate->ba(); }

void settle_bad(Ledger* ledger) { ledger->settle(); }

} // namespace report_filters
