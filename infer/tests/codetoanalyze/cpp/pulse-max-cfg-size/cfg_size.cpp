/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Recording which member function a pointer to member names must not change
// the size that limits the analysis of a procedure. The Makefile sets the limit
// to 49, the size of each of the first three procedures without the records
// (the padding statements only bring them to that size): one more and Pulse
// skips them. The last one is one over the limit and stays skipped.
namespace pulse_max_cfg_size {

struct Callback {
  void run();
};

// a discarded address, then a stored one, in straight-line code
int linear_npe_bad() {
  int pad = 0;
  pad = pad + 1;
  pad = pad + 1;
  pad = pad + 1;
  pad = pad + 1;
  &Callback::run;
  void (Callback::*method)() = &Callback::run;
  int* pointer = nullptr;
  return *pointer;
}

// a discarded address between an inner join and the outer one
void nested_join_npe_bad(bool b, bool b2) {
  if (b) {
    if (b2) {
      int* pointer = nullptr;
      *pointer = 1;
    }
    &Callback::run;
  }
}

// a discarded address at the end of the procedure, after a join
void function_end_npe_bad(bool b) {
  int v0 = 1;
  int v1;
  v1 = 1;
  int v2;
  v2 = 1;
  if (b) {
    int* pointer = nullptr;
    *pointer = 1;
  }
  &Callback::run;
}

// size 50: skipped, unless the size of the procedure is undercounted
void function_end_over_limit(bool b) {
  int v0 = 1;
  int v1 = 1;
  int v2;
  v2 = 1;
  if (b) {
    int* pointer = nullptr;
    *pointer = 1;
  }
  &Callback::run;
}

} // namespace pulse_max_cfg_size
