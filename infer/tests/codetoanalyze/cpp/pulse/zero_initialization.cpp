/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

namespace zero_initialization {

int global;

// An inline array longer than --clang-compound-literal-init-limit is
// zero-initialized with one builtin call. Its elements keep unknown contents:
// an element is also reached as [*(a + i)], which is another cell, so a zero
// stored in [a[i]] would survive a write made that way.
struct Pointers {
  int* ptrs[8];
};

int FN_array_member_element_bad() {
  Pointers a{};
  return *a.ptrs[3];
}

int array_member_offset_write_ok() {
  Pointers a{};
  *(a.ptrs + 3) = &global;
  return *a.ptrs[3];
}

int placement_value_init_keeps_freed_pointee_bad() {
  Pointers a;
  int* p = new int(1);
  a.ptrs[0] = p;
  delete p;
  new (&a) Pointers();
  return *p;
}

} // namespace zero_initialization
