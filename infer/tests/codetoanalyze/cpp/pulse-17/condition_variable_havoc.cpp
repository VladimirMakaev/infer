/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <condition_variable>
#include <mutex>

namespace condition_variable_havoc {

struct SharedState {
  int* value;
  bool ready;
};

// Expected: a null dereference after the wait. Another thread can clear the
// captured region's field while setting ready; the predicate permits that value.
int field_cell_can_be_cleared_bad(std::mutex& mutex,
                                std::condition_variable& cv,
                                SharedState* state) {
  if (state == nullptr) {
    return 0;
  }
  int value = 42;
  std::unique_lock<std::mutex> lock(mutex);
  state->value = &value;
  state->ready = false;
  cv.wait(lock, [state] {
    return (state->value == nullptr || *state->value > 0) && state->ready;
  });
  return *state->value;
}

struct ArrayState {
  int* slots[2];
  bool ready;
};

// The symbolic helper records a latent null dereference after the wait. Its
// concrete caller below establishes valid storage and must report that error.
int await_array_cell(std::mutex& mutex,
                     std::condition_variable& cv,
                     ArrayState* state) {
  if (state == nullptr) {
    return 0;
  }
  int value = 42;
  std::unique_lock<std::mutex> lock(mutex);
  state->slots[0] = &value;
  state->slots[1] = &value;
  state->ready = false;
  cv.wait(lock, [state] {
    return (state->slots[1] == nullptr || *state->slots[1] > 0) && state->ready;
  });
  return *state->slots[1];
}

// Expected: a null dereference from the modeled wake-up effect in await_array_cell.
// This valid-storage caller checks interprocedural reporting of the mutable array.
int array_cell_can_be_cleared_bad(std::mutex& mutex,
                                std::condition_variable& cv) {
  ArrayState state{};
  return await_array_cell(mutex, cv, &state);
}

struct CaptureRoot {
  SharedState* shared;
};

// Expected: no report. Distinct capture roots initially share one structure; the
// predicate requires the roots to remain aliases after any wake-up mutation.
int capture_roots_share_structure_ok(std::mutex& mutex,
                                    std::condition_variable& cv,
                                    SharedState* shared) {
  if (shared == nullptr) {
    return 0;
  }
  std::unique_lock<std::mutex> lock(mutex);
  shared->ready = false;
  CaptureRoot left{shared};
  CaptureRoot right{shared};
  cv.wait(lock, [&left, &right] {
    return left.shared != nullptr && right.shared != nullptr &&
           left.shared == right.shared && left.shared->ready;
  });
  if (left.shared != right.shared) {
    int* invalid = nullptr;
    return *invalid;
  }
  return 0;
}

} // namespace condition_variable_havoc
