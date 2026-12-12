/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>
#include <memory>

namespace unknown_call_subobject_nonnull {

struct Inner {
  int x;
};

struct Outer {
  int tag;
  Inner inner;
};

struct WithUnknownConstructor {
  WithUnknownConstructor(); // no body: an unknown call that receives the new object
  int tag;
  Inner inner;
};

struct Holder {
  int* pointer;
};

void unknown_use(Outer* outer); // no body
void unknown_reset(Holder* holder); // no body: may store null in holder->pointer
void unknown_unrelated(); // no body

// An unknown callee may free or adopt the object, but it cannot move the object to address 0,
// so the address of a sub-object stays non-null.
void new_then_unknown_call_ok() {
  Outer* outer = new Outer;
  unknown_use(outer);
  Inner* inner = &outer->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete outer;
}

void malloc_then_unknown_call_ok() {
  Outer* outer = static_cast<Outer*>(malloc(sizeof(Outer)));
  if (outer == nullptr) {
    return;
  }
  unknown_use(outer);
  Inner* inner = &outer->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  free(outer);
}

void new_with_unknown_constructor_ok() {
  WithUnknownConstructor* object = new WithUnknownConstructor;
  Inner* inner = &object->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

// The model of make_shared allocates the object without leak tracking, as the shared_ptr owns it,
// and then calls the constructor, here an unknown one.
void make_shared_with_unknown_constructor_ok() {
  std::shared_ptr<WithUnknownConstructor> object =
      std::make_shared<WithUnknownConstructor>();
  Inner* inner = &object->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
}

void make_shared_then_unknown_call_ok() {
  std::shared_ptr<Outer> outer = std::make_shared<Outer>();
  unknown_use(outer.get());
  Inner* inner = &outer->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
}

void new_then_unrelated_unknown_call_ok() {
  Outer* outer = new Outer;
  unknown_unrelated();
  Inner* inner = &outer->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete outer;
}

void address_taken_before_unknown_call_ok() {
  Outer* outer = new Outer;
  Inner* inner = &outer->inner;
  unknown_use(outer);
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete outer;
}

struct alignas(256) Aligned {
  int x;
};

struct WithAligned {
  int tag;
  Aligned aligned;
};

void unknown_use_aligned(WithAligned* object); // no body

void aligned_member_address_ok() {
  WithAligned* object = new WithAligned;
  unknown_use_aligned(object);
  Aligned* aligned = &object->aligned;
  if (aligned == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

// The address of a sub-object is not 0, but its low byte can be, and here always is.
void narrowed_member_address_bad() {
  WithAligned* object = new WithAligned;
  unknown_use_aligned(object);
  Aligned* aligned = &object->aligned;
  unsigned char low = static_cast<unsigned char>(reinterpret_cast<uintptr_t>(aligned));
  if (low == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

void narrowed_member_address_without_unknown_call_bad() {
  WithAligned* object = new WithAligned;
  Aligned* aligned = &object->aligned;
  unsigned char low = static_cast<unsigned char>(reinterpret_cast<uintptr_t>(aligned));
  if (low == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

void narrowed_element_address_bad() {
  Aligned* elements = new Aligned[2];
  unsigned char low = static_cast<unsigned char>(reinterpret_cast<uintptr_t>(elements + 1));
  if (low == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete[] elements;
}

// The address says nothing about liveness: what was freed stays freed.
void use_after_delete_through_member_address_bad() {
  Outer* outer = new Outer;
  Inner* inner = &outer->inner;
  unknown_use(outer);
  delete outer;
  inner->x = 1;
}

Outer* new_outer_or_null(bool make) { return make ? new Outer : nullptr; }

// The summary of the factory carries the mark of the object it allocates.
void factory_result_then_unknown_call_ok() {
  Outer* outer = new_outer_or_null(true);
  unknown_use(outer);
  Inner* inner = &outer->inner;
  if (inner == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete outer;
}

void null_factory_result_after_unknown_call_bad() {
  Outer* outer = new_outer_or_null(false);
  unknown_use(outer);
  outer->tag = 1;
}

// Only addresses are protected: a pointer stored in the object may still be null after an
// unknown call.
void stored_pointer_after_unknown_call_bad() {
  int value = 0;
  Holder* holder = new Holder;
  holder->pointer = &value;
  unknown_reset(holder);
  int* pointer = holder->pointer;
  if (pointer == nullptr) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete holder;
}

void null_object_after_unknown_call_bad() {
  Outer* outer = nullptr;
  unknown_use(outer);
  outer->tag = 1;
}

void leak_after_unrelated_unknown_call_bad() {
  Outer* outer = new Outer;
  outer->tag = 1;
  unknown_unrelated();
}

void make_shared_no_leak_ok() {
  std::shared_ptr<Outer> outer = std::make_shared<Outer>();
  outer->tag = 1;
}

} // namespace unknown_call_subobject_nonnull
