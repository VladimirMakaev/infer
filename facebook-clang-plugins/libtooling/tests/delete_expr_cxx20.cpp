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
enum class align_val_t : size_t {};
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

struct alignas(64) OverAligned {
  void operator delete(void* p);
  void operator delete(void* p, std::align_val_t alignment);
};

// lookup hides the declaration reached through the shared virtual base
struct DominatedBase {
  void operator delete(void* p);
};

struct Preferred : virtual DominatedBase {
  void operator delete(void* p);
};

struct PreferredMiddle : Preferred {};

struct DominatedItem : virtual DominatedBase, PreferredMiddle {};

// a placement form, not a replaceable global deallocation function
void operator delete(void* p, int placement);

void test_dominated(DominatedItem* item, Plain* plain) {
  delete item;
  ::operator delete(plain);
  ::operator delete(plain, 0);
}

void test(Plain* plain,
          Member* member,
          Inherited* inherited,
          Sized* sized,
          Array* array,
          Destroying* destroying,
          Virtual* virt,
          OverAligned* over_aligned) {
  delete plain;
  delete member;
  ::delete member;
  delete inherited;
  delete sized;
  delete[] array;
  delete destroying;
  delete virt;
  delete over_aligned;
}
