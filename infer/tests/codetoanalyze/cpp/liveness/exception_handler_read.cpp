/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdexcept>

namespace exception_handler_read {

void track_step();
bool publish_step();
void quiet_step() noexcept;
void report_phase(const char* phase);

// The handler prints the phase reached when track_step() or publish_step()
// throws, so both stores in the branch are read. FP: DEAD_STORE on both,
// because the branch returns from inside the try block.
void FP_phase_read_by_handler_ok(bool flag) {
  const char* phase = "initial";
  try {
    if (flag) {
      phase = "tracking";
      track_step();
      phase = "publication";
      if (!publish_step()) {
        throw std::runtime_error("refused");
      }
      return;
    }
    track_step();
  } catch (std::exception&) {
    report_phase(phase);
  }
}

void branch_without_return_ok(bool flag) {
  const char* phase = "initial";
  try {
    if (flag) {
      phase = "tracking";
      track_step();
      phase = "publication";
      publish_step();
    } else {
      track_step();
    }
  } catch (std::exception&) {
    report_phase(phase);
  }
}

void explicit_throw_ok(bool flag) {
  const char* phase = "initial";
  try {
    if (flag) {
      phase = "publication";
      throw std::runtime_error("refused");
    }
    track_step();
  } catch (std::exception&) {
    report_phase(phase);
  }
}

void noexcept_overwrite_bad() {
  const char* phase = "tracking";
  quiet_step();
  phase = "publication";
  report_phase(phase);
}

// no handler here reads the first store, even if track_step() throws
void ordinary_overwrite_bad() {
  const char* phase = "tracking";
  track_step();
  phase = "publication";
  report_phase(phase);
}

} // namespace exception_handler_read
