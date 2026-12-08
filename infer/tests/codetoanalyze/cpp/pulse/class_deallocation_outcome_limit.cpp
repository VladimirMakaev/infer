/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A delete through a deallocation function defined in no translation unit of
// this test keeps two outcomes when the object points to what the caller
// knows: the storage is released and nothing else happens, or the function
// changes what the object reaches. Each such delete doubles the states, and
// the disjunct limit drops states by position, so after enough of them the
// outcome an earlier report depends on can be gone.
namespace class_deallocation_outcome_limit {

struct OpaqueSlot {
  int** slot;
  ~OpaqueSlot() {}
  static void operator delete(void* p) noexcept;
};

struct OpaqueCounter {
  int* count;
  ~OpaqueCounter() {}
  static void operator delete(void* p) noexcept;
};

int five_later_deletes_keep_earlier_delete_bad() {
  int count = 0;
  int* value = new int(21);
  delete value;
  delete new OpaqueSlot{&value};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  return *value;
}

// FN: the outcome in which the first delete leaves value as it was is
// dropped by the disjunct limit
int FN_six_later_deletes_keep_earlier_delete_bad() {
  int count = 0;
  int* value = new int(21);
  delete value;
  delete new OpaqueSlot{&value};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  delete new OpaqueCounter{&count};
  return *value;
}

} // namespace class_deallocation_outcome_limit
