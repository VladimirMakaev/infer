/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>

namespace pointer_integer_round_trip {

// a pointer converted to an integer as wide as a pointer and back keeps what is known about it

void deleted_round_trip_through_intptr_bad() {
  int* p = new int(1);
  delete p;
  int* q = (int*)(intptr_t)p;
  *q = 2;
}

void live_round_trip_through_intptr_ok() {
  int* p = new int(1);
  int* q = (int*)(intptr_t)p;
  *q = 2;
  delete q;
}

} // namespace pointer_integer_round_trip
