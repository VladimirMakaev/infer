/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Where the analysis cuts a recursion cycle, the call has no summary and its
// result is unknown. The _ok tests dereference null only when a value computed
// through the cycle is not the one the code computes, so they are reported
// exactly when the call they go through was cut. The cuts must not depend on
// which procedure of the cycle the analysis starts from.

namespace recursion_cut {

// a simple cycle: cycle_a -> cycle_b -> cycle_c -> cycle_a, cut at the call
// into cycle_a

int cycle_b(int n);
int cycle_c(int n);

int cycle_a(int n) {
  if (n <= 0) {
    return 1;
  }
  return cycle_b(n - 1);
}

int cycle_b(int n) {
  if (n <= 0) {
    return 2;
  }
  return cycle_c(n - 1);
}

int cycle_c(int n) {
  if (n <= 0) {
    return 3;
  }
  return cycle_a(n - 1);
}

void cycle_value_through_kept_call_bad() {
  if (cycle_b(1) == 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void cycle_value_through_kept_call_ok() {
  if (cycle_b(1) != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

// FP: cycle_c's call to cycle_a is where the cycle is cut, so cycle_c(1) is
// unknown
void FP_cycle_value_through_cut_call_ok() {
  if (cycle_c(1) != 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// a component that is not a simple cycle, made of the cycles
// scc_a -> scc_d -> scc_c -> scc_a and scc_c -> scc_d -> scc_c: its analysis
// always starts from its minimum scc_a, so the calls cut are always the ones
// into scc_a and into scc_c

int scc_c(int n);
int scc_d(int n);

int scc_a(int n) {
  if (n <= 0) {
    return 1;
  }
  return scc_d(n - 1);
}

int scc_c(int n) {
  if (n <= 0) {
    return 2;
  }
  if (n == 5) {
    return scc_a(0);
  }
  return scc_d(n - 1);
}

int scc_d(int n) {
  if (n <= 0) {
    return 3;
  }
  return scc_c(n - 1);
}

void scc_value_through_kept_call_bad() {
  if (scc_c(1) == 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void scc_value_through_kept_call_ok() {
  if (scc_c(1) != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void scc_value_through_call_from_minimum_ok() {
  if (scc_a(1) != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

// FP: scc_c's call to scc_a, the minimum of the component, is cut, so scc_c(5)
// is unknown, also when the analysis of the component starts from scc_c or
// scc_d
void FP_scc_value_through_call_into_minimum_ok() {
  if (scc_c(5) != 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// FP: scc_d's call to scc_c closes the cycle that is left once the call into
// scc_a is cut
void FP_scc_value_through_call_into_remaining_minimum_ok() {
  if (scc_d(1) != 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// a component that exists only in the code: the call from infeasible_a to
// infeasible_b is on a path that cannot be taken, so no call of it is cut and
// infeasible_b gets the summary of infeasible_a

int* infeasible_b(int n, int unused);

int* infeasible_a(int n) {
  if (n < 0) {
    if (n >= 0) {
      return infeasible_b(n, 0);
    }
  }
  return nullptr;
}

int* infeasible_b(int n, int unused) { return infeasible_a(n); }

void infeasible_cycle_value_bad() { *infeasible_b(0, 0) = 1; }

void infeasible_cycle_value_ok() {
  if (infeasible_b(0, 0) != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

void infeasible_cycle_control_bad() {
  int* p = nullptr;
  *p = 1;
}

} // namespace recursion_cut
