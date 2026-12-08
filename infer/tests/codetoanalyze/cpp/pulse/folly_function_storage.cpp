/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <new>

// The constructor and operator= models of folly::Function (PulseModelsCpp's
// Function.assign) mark the object's own members initialized. They must mark
// exactly the members a declaration marks uninitialized, and no others: here
// the union [data_], which the uninitialized check does not track. A callee's
// summary that marks more replaces the cells its caller already has, and a read
// of storage that was never written goes unreported.

// Minimal folly::Function caricature, with folly's layout: [data_] is a union
// with an empty constructor, so a constructor that stores nothing in it --
// folly with a captureless lambda -- leaves it as it was.
namespace folly {

template <class FunctionType>
class Function;

template <class ReturnType, class... Args>
class Function<ReturnType(Args...)> {
 public:
  union Data {
    Data() {}
    void* big;
    unsigned char tiny[6 * sizeof(void*)];
  };

  Function() noexcept : call_(nullptr), exec_(nullptr) {}

  template <class Fun>
  Function(Fun&&) : call_(nullptr), exec_(nullptr) {}

  ReturnType (*call_)(Data&, Args&&...);
  void* exec_;
  Data data_;
};

} // namespace folly

namespace folly_function_storage {

using Fn = folly::Function<long()>;

// Pointer-sized words, enough for one Fn. Pulse tracks such a block as a whole:
// it is uninitialized, and so is every cell later reached inside it.
Fn* allocateSlot() { return static_cast<Fn*>(std::malloc(8 * sizeof(void*))); }

// Builds a Function in the slot and returns its inline buffer, whose address is
// taken before the Function exists.
Fn::Data* emplace(Fn* slot) {
  Fn::Data* buffer = &slot->data_;
  new (slot) Fn([] { return 1L; });
  return buffer;
}

// Where the last slot keeps a word it is about to fill.
void** lastWord = nullptr;

// The Function stores nothing in [data_], so its buffer still holds whatever
// the slot held.
bool read_inline_buffer_after_emplace_bad() {
  Fn* slot = allocateSlot();
  if (slot == nullptr) {
    return false;
  }
  lastWord = &slot->data_.big;
  emplace(slot);
  bool set = slot->data_.big != nullptr;
  std::free(slot);
  return set;
}

// Control: the members the model does represent are initialized by it.
bool read_exec_after_emplace_ok() {
  Fn* slot = allocateSlot();
  if (slot == nullptr) {
    return false;
  }
  lastWord = &slot->exec_;
  emplace(slot);
  bool set = slot->exec_ != nullptr;
  std::free(slot);
  return set;
}

// Control: the buffer read is fine once something is stored in it.
bool read_inline_buffer_after_store_ok() {
  Fn* slot = allocateSlot();
  if (slot == nullptr) {
    return false;
  }
  lastWord = &slot->data_.big;
  Fn::Data* buffer = emplace(slot);
  buffer->big = nullptr;
  bool set = slot->data_.big != nullptr;
  std::free(slot);
  return set;
}

// Control, for liveness: the same read with no Function built at all.
bool read_inline_buffer_of_raw_slot_bad() {
  Fn* slot = allocateSlot();
  if (slot == nullptr) {
    return false;
  }
  bool set = slot->data_.big != nullptr;
  std::free(slot);
  return set;
}

} // namespace folly_function_storage
