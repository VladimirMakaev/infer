/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lock_cycles_crossfile.h"

namespace lock_cycles_crossfile {

void FN_cross_c_then_a_bad() {
  std::lock_guard<std::mutex> lc(cross_c);
  std::lock_guard<std::mutex> la(cross_a);
  work();
}

} // namespace lock_cycles_crossfile
