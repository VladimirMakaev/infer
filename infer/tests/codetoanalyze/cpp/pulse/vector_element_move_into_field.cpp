/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <utility>
#include <vector>

namespace vector_element_move_into_field {

struct Pixel {
  int value = 1;
};

struct Slot {
  std::shared_ptr<Pixel> pixel;
};

// A non-null element reached through a range-for reference and moved into the
// field of a freshly constructed struct is reported as null: the report names
// the field's default construction, as if the move had not overwritten it.
int FP_move_element_into_fresh_field_ok() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(std::make_shared<Pixel>());
  int sum = 0;
  for (auto& value : batch) {
    Slot slot;
    slot.pixel = std::move(value);
    sum += slot.pixel->value;
  }
  return sum;
}

// the same loop over an empty element: the moved-in pointer is null
int move_empty_element_into_fresh_field_bad() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(std::shared_ptr<Pixel>());
  int sum = 0;
  for (auto& value : batch) {
    Slot slot;
    slot.pixel = std::move(value);
    sum += slot.pixel->value;
  }
  return sum;
}

int move_checked_element_into_fresh_field_ok() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(std::make_shared<Pixel>());
  int sum = 0;
  for (auto& value : batch) {
    if (!value) {
      continue;
    }
    Slot slot;
    slot.pixel = std::move(value);
    sum += slot.pixel->value;
  }
  return sum;
}

int move_front_element_into_fresh_field_ok() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(std::make_shared<Pixel>());
  Slot slot;
  slot.pixel = std::move(batch.front());
  return slot.pixel->value;
}

} // namespace vector_element_move_into_field
