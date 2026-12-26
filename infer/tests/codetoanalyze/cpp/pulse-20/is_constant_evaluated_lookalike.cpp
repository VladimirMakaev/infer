/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a static member function spelled like std::is_constant_evaluated() is not the standard query
struct std {
  static bool is_constant_evaluated() { return true; }
  static bool is_constant_evaluated(int) { return true; }
};

void static_method_named_like_query_bad() {
  int* p = nullptr;
  if (std::is_constant_evaluated()) {
    *p = 1;
  }
}

void static_method_overload_named_like_query_bad() {
  int* p = nullptr;
  if (std::is_constant_evaluated(0)) {
    *p = 1;
  }
}
