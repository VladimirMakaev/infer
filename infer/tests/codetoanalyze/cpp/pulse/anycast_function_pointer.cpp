/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A type-erased holder in the style of std::any: the constructor stores a pointer to a dispatch
// function that knows the stored type, and every later operation calls through that pointer.

namespace anycast_function_pointer {

enum Op { kTag, kCopy };

struct Holder;
typedef int (*Dispatch)(Op op, const Holder* self, Holder* dst);

template <class T>
struct TypeTag;
template <>
struct TypeTag<int> {
  static const int value = 1;
};
template <>
struct TypeTag<float> {
  static const int value = 2;
};

template <class T>
int dispatch_for(Op op, const Holder* self, Holder* dst);

struct Holder {
  Dispatch dispatch;
  void* storage;

  Holder() : dispatch(nullptr), storage(nullptr) {}

  template <class T>
  explicit Holder(T* value) : dispatch(&dispatch_for<T>), storage(value) {}

  Holder(const Holder& other) : dispatch(nullptr), storage(nullptr) {
    if (other.dispatch != nullptr) {
      other.dispatch(kCopy, &other, this);
    }
  }

  Holder(Holder&& other) : dispatch(other.dispatch), storage(other.storage) {
    other.dispatch = nullptr;
    other.storage = nullptr;
  }
};

template <class T>
int dispatch_for(Op op, const Holder* self, Holder* dst) {
  switch (op) {
    case kTag:
      return TypeTag<T>::value;
    case kCopy:
      dst->dispatch = self->dispatch;
      dst->storage = self->storage;
      return 0;
  }
  return 0;
}

template <class T>
T* holder_cast(const Holder* h) {
  if (h->dispatch == nullptr) {
    return nullptr;
  }
  if (h->dispatch(kTag, h, nullptr) != TypeTag<T>::value) {
    return nullptr;
  }
  return static_cast<T*>(h->storage);
}

template <class T>
bool holds(const Holder& h) {
  return h.dispatch != nullptr && h.dispatch(kTag, &h, nullptr) == TypeTag<T>::value;
}

// reads the tag without checking that the holder has a value
inline int tag_only(const Holder& h) { return h.dispatch(kTag, &h, nullptr); }

int direct_ctor_ok() {
  int x = 42;
  Holder h(&x);
  return *holder_cast<int>(&h);
}

int copy_after_ctor_ok() {
  int x = 42;
  Holder h(&x);
  Holder c(h);
  return *holder_cast<int>(&c);
}

int copy_after_tag_guard_ok() {
  int x = 42;
  Holder h(&x);
  if (!holds<int>(h)) {
    return 0;
  }
  Holder c(h);
  return *holder_cast<int>(&c);
}

int empty_bad() {
  Holder h;
  return *holder_cast<int>(&h);
}

int copied_empty_bad() {
  Holder h;
  Holder c(h);
  return *holder_cast<int>(&c);
}

int live_wrong_tag_bad() {
  int x = 42;
  Holder h(&x);
  return static_cast<int>(*holder_cast<float>(&h));
}

int moved_from_tag_only_bad() {
  int x = 42;
  Holder h(&x);
  Holder moved(static_cast<Holder&&>(h));
  return tag_only(h);
}

int manifest_null_bad() {
  int* p = nullptr;
  Holder h(p);
  return *holder_cast<int>(&h);
}

} // namespace anycast_function_pointer
