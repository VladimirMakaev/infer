/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstring>
#include <memory>

// Known false positive. A const accessor reads a tag byte out of its slot with
// memcpy and returns the slot as an `Aux*` only when the tag says so. Calling
// it twice, the second call in the true arm of the first, is reported as a
// null dereference although nothing changes the slot in between. Keeping the
// first result is silent; an empty (default-constructed) slot must keep
// reporting.

namespace tagged_slot_accessor {

struct Box {
  unsigned char tag;
  float zoom;
};

struct Aux {
  unsigned char tag;
  float zoom;
};

struct Children {
  std::unique_ptr<Box> slot;

  const Aux* aux() const {
    const Box* b = slot.get();
    if (b == nullptr) {
      return nullptr;
    }
    unsigned char tag;
    std::memcpy(&tag, b, 1);
    return tag == 255 ? reinterpret_cast<const Aux*>(b) : nullptr;
  }
};

float FP_repeated_accessor_ok(const Children& c, float fallback) {
  return c.aux() ? c.aux()->zoom : fallback;
}

float kept_result_ok(const Children& c, float fallback) {
  const Aux* p = c.aux();
  return p ? p->zoom : fallback;
}

float empty_slot_bad() {
  Children c;
  return c.aux()->zoom;
}

} // namespace tagged_slot_accessor
