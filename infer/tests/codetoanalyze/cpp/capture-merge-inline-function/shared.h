/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Both one.cpp and two.cpp define the shared_ functions, and one.cpp defines them with
// SHARED_CHECKS. The capture keeps one row for each of them, which must not depend on how the two
// files were captured. one.cpp's row of shared_deref has the smaller attributes but the larger
// control-flow graph and more callees, so that only the attributes rule keeps two.cpp's row.

inline int checked_null_value() { return 0; }

inline int shared_deref(int* p) {
#ifdef SHARED_CHECKS
  if (p == nullptr) {
    return checked_null_value();
  }
#endif
  return *p;
}

inline int shared_checked_deref(int* p) { return p == nullptr ? 0 : *p; }
