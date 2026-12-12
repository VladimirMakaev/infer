/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// A check helper calls a lambda whose failure branch stops in many ways. Keeping
// the path that returns from the lambda must not cost the helper any of the ways
// it stops: a caller that passes arguments failing the check relies on one of
// them, and another way it stops can show that stopping is not about a failure.

void* headerLookup(const char* name); // listed nullable in the Makefile

namespace check_failure_exits {

[[noreturn]] void stop(int reason);
int selector();

[[noreturn]] void end(int reason) { stop(reason); }

[[noreturn]] void dispatch(int x) {
  switch (x) {
    case 0:
      end(0);
    case 1:
      end(1);
    case 2:
      end(2);
    case 3:
      end(3);
    case 4:
      end(4);
    case 5:
      end(5);
    case 6:
      end(6);
    case 7:
      end(7);
    case 8:
      end(8);
    case 9:
      end(9);
    case 10:
      end(10);
    case 11:
      end(11);
    case 12:
      end(12);
    case 13:
      end(13);
    case 14:
      end(14);
    case 15:
      end(15);
    case 16:
      end(16);
    case 17:
      end(17);
    case 18:
      end(18);
    case 19:
      end(19);
    case 20:
      end(20);
    case 21:
      end(21);
    default:
      end(-1);
  }
}

struct Result {
  bool has_value;
  size_t n;
  size_t value() {
    if (!has_value)
      stop(-2);
    return n;
  }
};

void wrapped_check(Result& result, size_t n, int mode) {
  [&](const size_t& lhs, const size_t& rhs) {
    if (lhs != rhs)
      dispatch(mode);
  }(result.value(), n);
}

void nullable_direct_control_bad() {
  if (!headerLookup("direct"))
    stop(-3);
}

void nullable_wrapped_control_bad() {
  if (headerLookup("control"))
    return;
  Result result{true, 0};
  wrapped_check(result, 1, 18);
}

// the check fails for these arguments: only the way the helper stops for mode
// 19 applies here
void nullable_wrapped_check_bad() {
  if (headerLookup("wrapped"))
    return;
  Result result{true, 0};
  wrapped_check(result, 1, 19);
}

// the same stop is reached when the lookup succeeds, so stopping is not the
// reaction to its failure
void same_fatal_site_reached_on_success_ok() {
  auto p = headerLookup("same");
  Result result{true, 0};
  if (!p) {
    wrapped_check(result, 1, 18);
  } else if (selector()) {
    wrapped_check(result, 1, 19);
  }
}

} // namespace check_failure_exits
