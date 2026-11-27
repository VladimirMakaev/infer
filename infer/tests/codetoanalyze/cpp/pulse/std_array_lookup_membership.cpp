/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>

// The second family that the std::array model fixes: a membership proof made by
// one lookup over the array must survive a second, identical lookup. Before the
// model, begin() and end() were unknown calls, so the iteration told Pulse
// nothing and the "not found" path stayed feasible after the key had already
// been shown to be present.
//
// Read the FN_ cases here together: the true positive of this shape is NOT
// reported on any precisely analysed container, including a plain C array,
// which is a pre-existing false negative in lookup-returns-a-pointer-from-a-loop
// and not something this model introduces. The C-array twin is what shows the
// gap is independent of std::array -- without it, the std::array FN_ would look
// like a regression caused by this change.

namespace std_array_lookup_membership {

struct Entry {
  int key;
  int value;
};

const Entry* arr_find(const std::array<Entry, 4>& t, int key) {
  for (const auto& e : t) {
    if (e.key == key) {
      return &e;
    }
  }
  return nullptr;
}

const Entry* raw_find(const Entry (&t)[4], int key) {
  for (const auto& e : t) {
    if (e.key == key) {
      return &e;
    }
  }
  return nullptr;
}

// The false positive: the first lookup proves key 2 is present, the second
// lookup of the same key in the same unchanged table is reported possibly-null.
int arr_present_twice_ok(const std::array<Entry, 4>& t) {
  const Entry* first = arr_find(t, 2);
  if (first == nullptr) {
    return 0;
  }
  return arr_find(t, 2)->value;
}

int raw_present_twice_ok(const Entry (&t)[4]) {
  const Entry* first = raw_find(t, 2);
  if (first == nullptr) {
    return 0;
  }
  return raw_find(t, 2)->value;
}

// A guarded lookup must stay silent, and this one already does.
int arr_checked_ok(const std::array<Entry, 4>& t, int k) {
  const Entry* p = arr_find(t, k);
  if (p) {
    return p->value;
  }
  return 0;
}

// The true positive of this shape. It is reported today only because the
// unknown begin()/end() make the analysis imprecise; once the elements are
// addressed precisely it goes quiet, exactly as the C-array twin below already
// does. Recorded as a known gap, see pulse-lookup-returns-pointer-fn.
int FN_arr_unchecked_bad(const std::array<Entry, 4>& t, int k) {
  return arr_find(t, k)->value;
}

// The same shape over a plain C array, silent BEFORE this change. This is the
// control proving the gap above is pre-existing rather than introduced here.
int FN_raw_unchecked_bad(const Entry (&t)[4], int k) {
  return raw_find(t, k)->value;
}

// Positive control for the file: unrelated to the container, must always report.
int manifest_null_bad() {
  const Entry* p = nullptr;
  return p->value;
}

} // namespace std_array_lookup_membership
