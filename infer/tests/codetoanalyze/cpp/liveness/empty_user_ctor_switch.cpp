/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The first directive of this file is no include guard, and does not hide the
// directive after it: a build with -DEMPTY_CTOR_COUNTING_SWITCH selects a
// marker that records an event.
#ifndef EMPTY_CTOR_COUNTING_SWITCH
#if 1
#endif
struct LookaheadMarker {
  LookaheadMarker() {}
};
#else
int lookahead_events;
struct LookaheadMarker {
  LookaheadMarker() { lookahead_events++; }
};
#endif

namespace empty_user_ctor_switch {

void guard_lookahead_marker_ok() { LookaheadMarker marker; }

int dead_scalar_bad(int n) {
  int scaled = n * 2;
  return 0;
}

} // namespace empty_user_ctor_switch
