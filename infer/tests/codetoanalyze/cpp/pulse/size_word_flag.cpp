/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A small vector that keeps its "allocated" flag in bit 0 of its size word, as
// absl::InlinedVector does. Value-initialization zeroes the pointer member of
// the storage union.

namespace size_word_flag {

struct Elem {
  Elem* child;
  void* other;
  bool reset;
};

unsigned long unknown_size();
Elem* unknown_alloc(unsigned long n);

struct SmallVec {
  struct Allocated {
    Elem* data;
    unsigned long capacity;
  };
  struct Inlined {
    alignas(Elem) unsigned char bytes[sizeof(Elem) * 4];
  };
  union Data {
    Allocated allocated;
    Inlined inlined;
  };

  unsigned long size_and_is_allocated;
  Data data_;

  SmallVec() : size_and_is_allocated(0) {}

  bool is_allocated() const { return size_and_is_allocated & 1; }
  unsigned long size() const { return size_and_is_allocated >> 1; }
  unsigned long capacity() const {
    return is_allocated() ? data_.allocated.capacity : 4;
  }
  Elem* data() {
    return is_allocated() ? data_.allocated.data
                          : reinterpret_cast<Elem*>(data_.inlined.bytes);
  }
  Elem* begin() { return data(); }
  Elem* end() { return data() + size(); }

  void set_size(unsigned long n) {
    size_and_is_allocated =
        (n << 1) | static_cast<unsigned long>(is_allocated());
  }

  void resize(unsigned long n) {
    if (n > capacity()) {
      data_.allocated.data = unknown_alloc(n);
      data_.allocated.capacity = n;
      size_and_is_allocated |= 1;
    }
    set_size(n);
  }
};

struct ArrayState {
  SmallVec elements;
};

// Pulse cannot decide bit 0 of `(n << 1) | 0` after an in-place resize, so
// data() may take the allocated branch and read the zeroed pointer member
void FP_resize_in_place_then_iterate_ok() {
  ArrayState* state = new ArrayState();
  state->elements.resize(unknown_size());
  for (Elem& e : state->elements) {
    e.reset = true;
  }
  delete state;
}

void resize_constant_then_iterate_ok() {
  ArrayState* state = new ArrayState();
  state->elements.resize(3);
  for (Elem& e : state->elements) {
    e.reset = true;
  }
  delete state;
}

void allocated_flag_with_zeroed_pointer_bad() {
  ArrayState* state = new ArrayState();
  state->elements.size_and_is_allocated = (2 << 1) | 1;
  for (Elem& e : state->elements) {
    e.reset = true;
  }
  delete state;
}

void null_element_bad() {
  Elem* e = nullptr;
  e->reset = true;
}

} // namespace size_word_flag
