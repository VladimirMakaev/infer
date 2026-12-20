/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lock_cycles_crossfile.h"

namespace lock_cycles_crossfile {

std::mutex cross_a, cross_b, cross_c;

void FN_cross_a_then_b_bad() {
  std::lock_guard<std::mutex> la(cross_a);
  std::lock_guard<std::mutex> lb(cross_b);
  work();
}

void FN_cross_b_then_c_bad() {
  std::lock_guard<std::mutex> lb(cross_b);
  std::lock_guard<std::mutex> lc(cross_c);
  work();
}

} // namespace lock_cycles_crossfile
