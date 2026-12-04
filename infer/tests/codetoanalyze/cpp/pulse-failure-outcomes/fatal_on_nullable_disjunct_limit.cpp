/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The fatal exit on the null branch is the evidence PULSE_FATAL_ON_NULLABLE_RETURN reports from.
// It must stay in the summary when more continuing paths than the disjunct limit allows come after
// it: the limit may drop continuing paths, but it must not trade the fatal one away for them.

void* headerLookup(const char* name); // listed nullable in the Makefile

[[noreturn]] void fatal_error();

// twenty distinct results: with the continuing path of the check, one more disjunct than the
// default limit of 20
int split_twenty(int x) {
  if (x == 0) return 0;
  if (x == 1) return 1;
  if (x == 2) return 2;
  if (x == 3) return 3;
  if (x == 4) return 4;
  if (x == 5) return 5;
  if (x == 6) return 6;
  if (x == 7) return 7;
  if (x == 8) return 8;
  if (x == 9) return 9;
  if (x == 10) return 10;
  if (x == 11) return 11;
  if (x == 12) return 12;
  if (x == 13) return 13;
  if (x == 14) return 14;
  if (x == 15) return 15;
  if (x == 16) return 16;
  if (x == 17) return 17;
  if (x == 18) return 18;
  return 19;
}

int fatal_on_null_before_many_paths_bad(int x) {
  int* p = static_cast<int*>(headerLookup("many"));
  if (!p) fatal_error();
  return *p + split_twenty(x);
}

// the same check with nothing after it: reported whatever the limit does
int fatal_on_null_alone_bad() {
  int* p = static_cast<int*>(headerLookup("alone"));
  if (!p) fatal_error();
  return *p;
}
