/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern int quiet_constructions;

struct ForwardQuiet {
  int data;
#if QUIET_ACTIVE
  ForwardQuiet() { quiet_constructions++; }
#else
  ForwardQuiet() {}
#endif
};

struct ReverseQuiet {
#if QUIET_ACTIVE
  ReverseQuiet() { quiet_constructions++; }
#else
  ReverseQuiet() {}
#endif
};
