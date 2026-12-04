/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>

// Known false positives. The std::unique_ptr model of default construction makes the stored
// pointer null but does not run the deleter's default constructor, so a stateful deleter's fields
// are unknown afterwards. A container that keeps its bucket count in the deleter of its
// bucket-array unique_ptr (as libc++'s hash tables do) then has the infeasible state "count > 0
// and array null", and a read guarded by the count is reported as a null dereference. The FP_ rows
// disappear when the deleter's constructed state is kept; the _bad control dereferences the
// default-constructed pointer without a guard and must stay reported.

namespace unique_ptr_deleter_constructed_state {

struct SizedDeleter {
  std::size_t n;
  SizedDeleter() : n(0) {}
  void operator()(int* p) const { delete[] p; }
};

struct Buckets {
  std::unique_ptr<int[], SizedDeleter> list;
  std::size_t count() const { return list.get_deleter().n; }
};

int FP_first_bucket_if_counted_ok() {
  Buckets b;
  if (b.count() > 0) {
    return b.list[0];
  }
  return 0;
}

int FP_local_first_if_counted_ok() {
  std::unique_ptr<int[], SizedDeleter> list;
  if (list.get_deleter().n > 0) {
    return list[0];
  }
  return 0;
}

struct PlainDeleter {
  void operator()(int* p) const { delete[] p; }
};

int deref_default_constructed_bad() {
  std::unique_ptr<int[], PlainDeleter> list;
  return list[0];
}

} // namespace unique_ptr_deleter_constructed_state
