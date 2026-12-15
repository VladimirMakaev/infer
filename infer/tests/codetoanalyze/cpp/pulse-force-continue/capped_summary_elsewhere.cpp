/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// definitions that capped_summary.cpp does not see

namespace capped_summary {

extern int opaque_marker;

void clear_elsewhere() { opaque_marker = 0; }

struct Reporter {
  virtual void fatal();
};

struct QuietReporter : Reporter {
  void fatal() override {}
};

void report_quietly() {
  QuietReporter reporter;
  reporter.fatal();
}

} // namespace capped_summary
