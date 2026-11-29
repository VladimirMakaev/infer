/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>

// A membership proof made by one lookup over the array does NOT survive a second, identical
// lookup. The std::array element model does not fix this family and does not claim to: these
// lookups iterate with a range-for, which lowers to pointer arithmetic and a dereference, and
// Pulse does not identify *(p + k) with p[k] -- the two are separate cells. The model gives the
// subscript forms one cell; it does not reach the iteration form. The names below record the
// behaviour MEASURED on this commit, not the behaviour we would like.
//
// The std::array and plain C-array halves fail in OPPOSITE directions, which is the useful thing
// in this file:
//   std::array  arr_find's loop stays imprecise, so the returned pointer is possibly-null on
//               every path. That catches the genuine bug (arr_unchecked_bad) but also reports two
//               cases that cannot fail (FP_arr_present_twice_ok, FP_arr_checked_ok).
//   C array     raw_find's loop is analysed precisely enough that nothing is reported at all --
//               correct on the safe case, and a false negative on the unsafe one
//               (FN_raw_unchecked_bad).
// So neither half is a regression caused by the element model: one is imprecise, the other is
// incomplete, and both predate it. See the engine gap tracked as arr[k] vs *(arr + k) identity.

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

// False positive: the first lookup proves key 2 is present, and the second lookup of the same key
// in the same unchanged table is still reported possibly-null. It reports on this commit.
int FP_arr_present_twice_ok(const std::array<Entry, 4>& t) {
  const Entry* first = arr_find(t, 2);
  if (first == nullptr) {
    return 0;
  }
  return arr_find(t, 2)->value;
}

// The C-array twin of the case above, and it is SILENT -- the control showing the false positive
// belongs to how the std::array lookup is analysed, not to the shape of the code.
int raw_present_twice_ok(const Entry (&t)[4]) {
  const Entry* first = raw_find(t, 2);
  if (first == nullptr) {
    return 0;
  }
  return raw_find(t, 2)->value;
}

// False positive: the lookup IS guarded, so this cannot dereference null, and it reports anyway.
// Same cause as the case above -- the pointer arr_find returns is possibly-null on every path.
int FP_arr_checked_ok(const std::array<Entry, 4>& t, int k) {
  const Entry* p = arr_find(t, k);
  if (p) {
    return p->value;
  }
  return 0;
}

// The true positive of this shape, and it IS reported -- an unguarded dereference of a lookup
// that can return null. Reported for the same reason the two cases above are: the loop is
// imprecise. The name carries no FP_/FN_ prefix because the behaviour here is correct.
int arr_unchecked_bad(const std::array<Entry, 4>& t, int k) {
  return arr_find(t, k)->value;
}

// The same unguarded shape over a plain C array, and it is SILENT: a genuine false negative, and
// pre-existing. This is the control proving the gap is independent of std::array.
int FN_raw_unchecked_bad(const Entry (&t)[4], int k) {
  return raw_find(t, k)->value;
}

// Positive control for the file: unrelated to the container, must always report.
int manifest_null_bad() {
  const Entry* p = nullptr;
  return p->value;
}

} // namespace std_array_lookup_membership
