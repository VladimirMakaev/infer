/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

namespace disjunct_rescue_partial {

// stops when tag is k
int step(int tag, int k) {
  if (tag == k) {
    abort();
  }
  return k;
}

#define STEPS4(k) \
  step(tag, k);   \
  step(tag, k + 1); \
  step(tag, k + 2); \
  step(tag, k + 3);
#define STEPS24 STEPS4(3) STEPS4(7) STEPS4(11) STEPS4(15) STEPS4(19) STEPS4(23)

// Two ways to return (tag 1, tag 2) after 24 calls that each stop for another tag: the limit keeps
// only stops, and one of the returns is kept beyond it.
int two_returns(int tag) {
  STEPS24
  if (tag == 1) {
    return 10;
  }
  if (tag == 2) {
    return 20;
  }
  abort();
}

// The caller rules out every stop and reaches the call on one path for both tags. The one return
// kept beyond the limit must not stand for both tags: force-continue still treats the summary as
// partial, and both null dereferences are found.
void both_tags_after_partial_summary_bad(int tag) {
  if (tag < 1 || tag > 2) {
    return;
  }
  two_returns(tag);
  if (tag == 1) {
    int* p = nullptr;
    *p = 1;
  } else {
    int* q = nullptr;
    *q = 2;
  }
}

} // namespace disjunct_rescue_partial
