/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "field_types.h"

namespace textual_field_types {

struct Range {
  unsigned char lo_;
  unsigned char hi_;
  int lo() const { return lo_; }
  int hi() const { return hi_; }
};

struct Table {
  unsigned char map_[256];
  Holder<Range> ranges_;

  int upper_sum_ok();
};

// Holder::get returns the array behind ranges_.data_.ptr_ only if the analysis finds the field ptr_
// through the type of ranges_.data_, PtrData<Range>; when it does not, the range is unknown and the
// index into map_ is reported.
int Table::upper_sum_ok() {
  Range* r = ranges_.get();
  int lo = r->lo() < 'a' ? 'a' : r->lo();
  int hi = r->hi() > 'z' ? 'z' : r->hi();
  int sum = 0;
  for (int c = lo + 'A' - 'a'; c <= hi + 'A' - 'a'; c++) {
    sum += map_[c];
  }
  return sum;
}

int index_past_end_bad() {
  unsigned char map[256];
  int i = 256;
  return map[i];
}

} // namespace textual_field_types
