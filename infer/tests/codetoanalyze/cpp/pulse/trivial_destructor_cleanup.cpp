/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace trivial_destructor_cleanup {

// Destroying an object whose members or bases have trivial destructors does not forget what they
// point to, whether the object is a local, a member or a base.

using Iterator = std::vector<int>::iterator;
int read_iterator(Iterator it) { return *it; }

struct Flag {
  int* target;
  ~Flag() = default;
};

struct FlagOwner {
  Flag member;
  ~FlagOwner() {}
  static void operator delete(void*) = delete;
};

struct FlagBase : Flag {
  explicit FlagBase(int* target) : Flag{target} {}
  ~FlagBase() {}
  static void operator delete(void*) = delete;
};

int guarded_after_plain_cleanup_ok() {
  std::vector<int> values{1};
  int flag = 0;
  {
    Flag frame{&flag};
    (void)frame;
  }
  return flag == 0 ? 0 : read_iterator(values.end());
}

int guarded_after_member_cleanup_ok() {
  std::vector<int> values{1};
  int flag = 0;
  {
    FlagOwner frame{Flag{&flag}};
    (void)frame;
  }
  return flag == 0 ? 0 : read_iterator(values.end());
}

int guarded_after_base_cleanup_ok() {
  std::vector<int> values{1};
  int flag = 0;
  {
    FlagBase frame{&flag};
    (void)frame;
  }
  return flag == 0 ? 0 : read_iterator(values.end());
}

int read_end_bad() {
  std::vector<int> values{1};
  return read_iterator(values.end());
}

} // namespace trivial_destructor_cleanup
