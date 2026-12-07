/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "protected_cross_tu_votes.h"

namespace protected_cross_tu_votes {

int ByValueCopy::inspect_copy(ByValueCopy copy) { return copy.inspect_ok(); }

int SharedReference::inspect_other(SharedReference& other) {
  return other.inspect_bad();
}

int PublicRouteFirst::private_read() { return helper_bad(); }

int PublicRouteFirst::read_both_routes() {
  std::unique_lock<std::mutex> empty;
  int x = guarded_read_ok(empty);
  return x + private_read();
}

int PrivateRouteFirst::private_read() { return helper_bad(); }

int PrivateRouteFirst::read_both_routes() {
  std::unique_lock<std::mutex> empty;
  int x = private_read();
  return x + guarded_read_ok(empty);
}

int SplitOwnership::inspect_copy(SplitOwnership copy) { return copy.inspect_ok(*this); }

int CopiedView::inspect_view(View copy) { return copy.target->inspect_bad(); }

int EqualReadsLeftFirst::read_both() {
  int x = left_bad();
  return x + FN_right_bad();
}

int EqualReadsRightFirst::read_both() {
  int x = right_bad();
  return x + FN_left_bad();
}

} // namespace protected_cross_tu_votes
