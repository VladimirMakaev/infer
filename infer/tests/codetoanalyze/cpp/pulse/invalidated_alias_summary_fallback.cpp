/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// Known false positive. When a callee invalidates two of its own values that are one address in
// the caller, summary application treats the pair's aliasing as observable and tries to
// specialise the summary for it. If that specialisation fails, the whole summary is dropped and
// the call is treated as unknown, so the caller loses every fact the callee established.
//
// Here `remove_at(i)` reads element `i` and then erases `begin() + i`. Called with 0, the element
// cell and the `begin()` cell are one address, both invalidated by the erase. The summary's write
// `flag = 1` is lost, and the null dereference guarded by `flag == 0` is reported although it is
// unreachable. With the summary applied the FP_ row disappears; the _bad control, guarded by the
// value the callee really writes, must stay reported.

namespace invalidated_alias_summary_fallback {

struct Elem {
  int k;
};

struct Owner {
  std::vector<Elem> items;
  int flag;

  void remove_at(int i) {
    int k = items[i].k; // reads element i
    flag = 1 + (k - k); // always 1, and keeps the read live
    items.erase(items.begin() + i);
  }

  void FP_flag_written_by_aliasing_callee_ok() {
    if (!items.empty()) {
      flag = 0;
      remove_at(0);
      if (flag == 0) {
        int* q = nullptr;
        *q = 1; // unreachable: remove_at sets flag to 1
      }
    }
  }

  void flag_written_by_aliasing_callee_bad() {
    if (!items.empty()) {
      flag = 0;
      remove_at(0);
      if (flag == 1) {
        int* q = nullptr;
        *q = 1;
      }
    }
  }

  // Control: element 1 and begin() are different cells, so there is no aliased pair, the summary
  // applies and the unreachable dereference stays silent.
  void flag_written_by_non_aliasing_callee_ok() {
    if (items.size() > 1) {
      flag = 0;
      remove_at(1);
      if (flag == 0) {
        int* q = nullptr;
        *q = 1;
      }
    }
  }
};

} // namespace invalidated_alias_summary_fallback
