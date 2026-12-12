/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>
#include <memory>
#include <utility>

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

// The model of the move writes null into the moved-from shared_ptr. When an unknown call has also
// given the fields of the object new values, comparing the sub-object's address with null reaches
// Pulse as an equality with that existing null value rather than as a test for 0, which is the
// only form the rule for sub-object addresses checks. The two cases above report in C++11 for this
// reason: there the variable is moved from the temporary that make_shared returns.
void FP_make_shared_then_move_and_unknown_call_ok() {
  std::shared_ptr<Outer> first = std::make_shared<Outer>();
  std::shared_ptr<Outer> second = std::move(first);
  unknown_use(second.get());
  Inner* inner = &second->inner;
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

// The address of a sub-object is not 0, but its low byte can be, and here always is. Pulse has no
// model of truncation: converting an address to a narrower integer gives the address itself, so
// the test of the low byte is taken as a test of an address known to be non-null and its zero
// branch is dropped. This holds for every address Pulse knows is non-null, with or without an
// unknown call, and whether the conversion is in the caller, in a callee, to an enum or through a
// bitfield.
void FN_narrowed_member_address_bad() {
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

void FN_narrowed_member_address_without_unknown_call_bad() {
  WithAligned* object = new WithAligned;
  Aligned* aligned = &object->aligned;
  unsigned char low = static_cast<unsigned char>(reinterpret_cast<uintptr_t>(aligned));
  if (low == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

void FN_narrowed_element_address_bad() {
  Aligned* elements = new Aligned[2];
  unsigned char low = static_cast<unsigned char>(reinterpret_cast<uintptr_t>(elements + 1));
  if (low == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete[] elements;
}

static unsigned char low_byte(const Aligned* aligned) {
  return static_cast<unsigned char>(reinterpret_cast<uintptr_t>(aligned));
}

void FN_narrowed_member_address_in_callee_bad() {
  WithAligned* object = new WithAligned;
  unknown_use_aligned(object);
  if (low_byte(&object->aligned) == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

enum class LowByte : unsigned char { Zero = 0 };

void FN_narrowed_member_address_to_enum_bad() {
  WithAligned* object = new WithAligned;
  unknown_use_aligned(object);
  if (static_cast<LowByte>(reinterpret_cast<uintptr_t>(&object->aligned)) == LowByte::Zero) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

struct LowBits {
  uintptr_t low : 8;
};

void FN_narrowed_member_address_through_bitfield_bad() {
  WithAligned* object = new WithAligned;
  unknown_use_aligned(object);
  LowBits bits;
  bits.low = reinterpret_cast<uintptr_t>(&object->aligned);
  uintptr_t low = bits.low;
  if (low == 0) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

// The same conversion of the same value gives the same result.
void narrowed_twice_ok() {
  WithAligned* object = new WithAligned;
  unknown_use_aligned(object);
  uintptr_t address = reinterpret_cast<uintptr_t>(&object->aligned);
  unsigned char first = static_cast<unsigned char>(address);
  unsigned char second = static_cast<unsigned char>(address);
  if (first != second) {
    int* missing = nullptr;
    *missing = 1;
  }
  delete object;
}

enum class AddressBits : uintptr_t {};

// A conversion as wide as an address keeps it: the pointer read back is the one deleted.
void use_after_delete_through_wide_enum_round_trip_bad() {
  int* allocation = new int;
  AddressBits bits = static_cast<AddressBits>(reinterpret_cast<uintptr_t>(allocation));
  int* alias = reinterpret_cast<int*>(static_cast<uintptr_t>(bits));
  delete allocation;
  *alias = 1;
}

// The address says nothing about liveness: what was freed stays freed.
void use_after_delete_through_member_address_bad() {
  Outer* outer = new Outer;
  unknown_use(outer);
  Inner* inner = &outer->inner;
  delete outer;
  inner->x = 1;
}

// The unknown call gives the fields of the object new values, the member's address included, so
// the delete does not reach the address saved before the call.
void FN_use_after_delete_through_member_address_saved_before_unknown_call_bad() {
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
