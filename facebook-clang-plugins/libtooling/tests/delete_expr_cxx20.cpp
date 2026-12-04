/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace std {
typedef decltype(sizeof(0)) size_t;
struct destroying_delete_t {
  explicit destroying_delete_t() = default;
};
} // namespace std

struct Plain {};

struct Member {
  void operator delete(void* p);
};

struct Inherited : Member {};

struct Sized {
  void operator delete(void* p, std::size_t size);
};

struct Array {
  void operator delete[](void* p);
};

struct Destroying {
  void operator delete(Destroying* p, std::destroying_delete_t tag);
};

struct Virtual {
  virtual ~Virtual();
};

void test(Plain* plain,
          Member* member,
          Inherited* inherited,
          Sized* sized,
          Array* array,
          Destroying* destroying,
          Virtual* virt) {
  delete plain;
  delete member;
  ::delete member;
  delete inherited;
  delete sized;
  delete[] array;
  delete destroying;
  delete virt;
}
