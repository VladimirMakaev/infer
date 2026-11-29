/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>
#include <utility>
#include <vector>

#if __cplusplus >= 201703L
namespace optional_contained_constructor {

struct Payload {
  std::vector<int> values;
  Payload() {}
};

// c1: captured constructor metadata reaches the vector default model too.
// Standard-library constructors absent from the captured metadata remain separate.
int c1_vector_emplace_ok() {
  std::optional<std::vector<int>> value;
  value.emplace();
  value->push_back(1);
  if (value->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// c2/c3: pinning the initial size proves the push makes the vector nonempty.
int c2_pin_size_ok() {
  std::optional<std::vector<int>> value;
  value.emplace();
  if (value->size() != 0) {
    return 0;
  }
  value->push_back(1);
  if (value->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int c3_pin_empty_ok() {
  std::optional<std::vector<int>> value;
  value.emplace();
  if (!value->empty()) {
    return 0;
  }
  value->push_back(1);
  if (value->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// c4: no push, so the empty branch is genuinely reachable and must report.
int c4_pin_size_no_push_bad() {
  std::optional<std::vector<int>> value;
  value.emplace();
  if (value->size() != 0) {
    return 0;
  }
  if (value->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// q1: running the captured Payload constructor supplies the initial size.
int q1_payload_emplace_ok() {
  std::optional<Payload> value;
  value.emplace();
  value->values.push_back(1);
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// q5: the matching captured copy constructor preserves the filled vector.
int q5_payload_emplace_filled_ok() {
  Payload filled;
  filled.values.push_back(1);
  std::optional<Payload> value;
  value.emplace(filled);
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// q4: optional move-assignment has its own approximation, unchanged here.
int FP_q4_in_place_move_assign_ok() {
  std::optional<Payload> source(std::in_place);
  source->values.push_back(1);
  std::optional<Payload> value;
  value = std::move(source);
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int q2_fill_then_assign_ok() {
  Payload filled;
  filled.values.push_back(1);
  std::optional<Payload> value;
  value = filled;
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int q3_assign_temporary_then_push_ok() {
  std::optional<Payload> value;
  value = Payload{};
  value->values.push_back(1);
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// m2: assignment is outside the constructor gate. This combined TU is quiet
// on the base; the standalone research probe's approximation remains separate.
int m2_vector_assign_then_push_ok() {
  std::vector<int> source;
  source.push_back(1);
  std::optional<std::vector<int>> value;
  value = source;
  value->push_back(1);
  if (value->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int payload_in_place_ok() {
  std::optional<Payload> value(std::in_place);
  value->values.push_back(1);
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int payload_no_push_bad() {
  std::optional<Payload> value;
  value.emplace();
  if (value->values.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Replacement must destroy the old vector allocation without renewing its elements.
int element_after_replacement_bad() {
  std::optional<Payload> value(std::in_place);
  value->values.push_back(1);
  int* old_element = &value->values.front();
  value.emplace();
  return *old_element;
}

int replacement_uses_new_payload_ok() {
  std::optional<Payload> value(std::in_place);
  value->values.push_back(1);
  value.emplace();
  value->values.push_back(2);
  return value->values.front();
}

// Invalidation with no subsequent renewal remains an error.
int vector_invalidation_before_renewal_bad() {
  std::vector<int> values;
  values.push_back(1);
  int* old_element = &values.front();
  values.clear();
  return *old_element;
}

// Construction renews the vector's model buffer, including the empty begin/end case.
bool renewed_empty_vector_iterators_ok() {
  std::optional<Payload> value(std::in_place);
  value->values.push_back(1);
  value.emplace();
  auto first = value->values.begin();
  auto last = value->values.end();
  return first == last;
}

// An iterator taken before emplace still denotes the old, destroyed allocation.
int iterator_before_renewal_bad() {
  std::optional<Payload> value(std::in_place);
  value->values.push_back(1);
  auto old_iterator = value->values.begin();
  value.emplace();
  return *old_iterator;
}

} // namespace optional_contained_constructor
#endif
