/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <new>

// A delete expression on an object whose class has no deallocation function
// of its own runs the global one. The analysis releases the storage as the
// standard library's does, also when the program replaces it: it does not run
// the replacement there (the known false negatives below). A direct call to a
// replacement is an ordinary call.

namespace global_deallocation_replacement {

struct Record {
  int value;
};

int deleted_record_read_bad() {
  auto* record = new Record{1};
  delete record;
  return record->value;
}

#if __cplusplus >= 201703L
struct alignas(64) Wide {
  int value;
};

// the same size as Wide, a different alignment
struct alignas(32) Other {
  char bytes[64];
};

// destroyed elements: an array of them carries a cookie, the element count
struct Element {
  int value;
  ~Element() {}
};

// a size of its own, and a destructor that is not trivial
struct Destroyed {
  int value;
  char tag[12];
  ~Destroyed() {}
};

int* guard;

} // namespace global_deallocation_replacement

void operator delete(void* p, std::size_t size) noexcept {
  using global_deallocation_replacement::Destroyed;
  if (size == sizeof(Destroyed)) {
    // the object, alive only if the program has not destroyed it
    static_cast<Destroyed*>(p)->value = 0;
  } else if (size != sizeof(global_deallocation_replacement::Record)) {
    global_deallocation_replacement::guard = nullptr;
  }
  ::operator delete(p);
}

void operator delete(void* p,
                     std::size_t size,
                     std::align_val_t alignment) noexcept {
  if (size != sizeof(global_deallocation_replacement::Wide) ||
      static_cast<std::size_t>(alignment) !=
          alignof(global_deallocation_replacement::Wide)) {
    global_deallocation_replacement::guard = nullptr;
  }
  ::operator delete(p, alignment);
}

void operator delete[](void* p, std::size_t size) noexcept {
  // two elements behind a cookie of one std::size_t (Itanium C++ ABI)
  using global_deallocation_replacement::Element;
  if (size != sizeof(std::size_t) + 2 * sizeof(Element)) {
    global_deallocation_replacement::guard = nullptr;
  }
  ::operator delete[](p);
}

namespace global_deallocation_replacement {

int sized_replacement_gets_object_size_ok() {
  int value = 17;
  guard = &value;
  delete new Record{0};
  return *guard;
}

// Known false negative: the analysis does not run the replacement, which
// receives the size of a double.
int FN_sized_replacement_gets_object_size_bad() {
  int value = 17;
  guard = &value;
  delete new double(2.0);
  return *guard;
}

int aligned_replacement_gets_object_alignment_ok() {
  int value = 17;
  guard = &value;
  delete new Wide{0};
  return *guard;
}

// Known false negative: as above, with the alignment of Other.
int FN_aligned_replacement_gets_object_alignment_bad() {
  int value = 17;
  guard = &value;
  delete new Other{};
  return *guard;
}

// The size clang passes for an array includes the cookie it allocates in front
// of the elements.
int sized_array_replacement_is_not_run_ok() {
  int value = 17;
  guard = &value;
  delete[] new Element[2];
  return *guard;
}

// Known false negative: as above, for an array of three elements.
int FN_sized_array_replacement_gets_array_size_bad() {
  int value = 17;
  guard = &value;
  delete[] new Element[3];
  return *guard;
}

// a direct call runs the body of the replacement, which writes to an object
// whose lifetime has ended
void direct_replacement_writes_destroyed_object_bad() {
  auto* p = new Destroyed{21, {}};
  p->~Destroyed();
  ::operator delete(p, sizeof(Destroyed));
}

void destroyed_object_storage_released_ok() {
  auto* p = new Destroyed{21, {}};
  p->~Destroyed();
  ::operator delete(p);
}
#endif

} // namespace global_deallocation_replacement
