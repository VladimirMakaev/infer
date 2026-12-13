/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See pool.h. This file contains the marker REPORT-FILTER-MARKER, so
// --report-block-list-files-containing filters out its reports.

#include "pool.h"

namespace report_filters {

void Ledger::settle() { close_locked(); }

void Ledger::close_locked() {
  std::lock_guard<std::mutex> l(m_);
  post();
}

void Ledger::post() { std::lock_guard<std::mutex> l(m_); }

} // namespace report_filters
