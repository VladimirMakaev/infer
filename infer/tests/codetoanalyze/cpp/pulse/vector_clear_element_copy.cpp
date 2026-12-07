/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdlib>
#include <memory>
#include <vector>

namespace vector_clear_element_copy {

struct Pipe {
  void close();
};

// The vectors below hold `count` owners of one pipe made by make_shared, and
// count is not 0, so every copy of an element owns the pipe too.

// Copies of the elements of a vector stay valid when the vector is cleared:
// clear() destroys the vector's own shared_ptr objects, not the copies.

void copy_through_begin_then_clear_ok(std::size_t count) {
  if (count == 0) {
    return;
  }
  std::vector<std::shared_ptr<Pipe>> pipes(count, std::make_shared<Pipe>());
  std::shared_ptr<Pipe> copy = *pipes.begin();
  pipes.clear();
  copy->close();
}

void copy_all_then_clear_ok(std::size_t count) {
  if (count == 0) {
    return;
  }
  std::vector<std::shared_ptr<Pipe>> pipes(count, std::make_shared<Pipe>());
  std::vector<std::shared_ptr<Pipe>> copies;
  for (auto& pipe : pipes) {
    copies.push_back(pipe);
  }
  pipes.clear();
  for (auto& copy : copies) {
    copy->close();
  }
}

void copy_first_into_vector_then_clear_ok(std::size_t count) {
  if (count == 0) {
    return;
  }
  std::vector<std::shared_ptr<Pipe>> pipes(count, std::make_shared<Pipe>());
  std::vector<std::shared_ptr<Pipe>> copies;
  copies.push_back(*pipes.begin());
  pipes.clear();
  (*copies.begin())->close();
}

// The vector's own element, used through a reference after clear(), is gone.

void reference_through_begin_then_clear_bad(std::size_t count) {
  if (count == 0) {
    return;
  }
  std::vector<std::shared_ptr<Pipe>> pipes(count, std::make_shared<Pipe>());
  std::shared_ptr<Pipe>& first = *pipes.begin();
  pipes.clear();
  first->close();
}

// clear() still destroys the elements: the object a unique_ptr element owned
// is deleted.

void raw_pointer_of_unique_element_then_clear_bad() {
  std::vector<std::unique_ptr<Pipe>> pipes;
  pipes.push_back(std::unique_ptr<Pipe>(new Pipe()));
  Pipe* raw = pipes[0].get();
  pipes.clear();
  raw->close();
}

// A copy of an empty element is null, whether or not the vector is cleared.

void empty_element_copy_then_clear_bad() {
  std::vector<std::shared_ptr<Pipe>> pipes;
  pipes.push_back(nullptr);
  std::shared_ptr<Pipe> copy = *pipes.begin();
  pipes.clear();
  copy->close();
}

// When the size of a vector is not known, the slot that begin() points to may
// be past the end: clear() then destroys nothing there, and the code after it
// still runs, e.g. on the empty vector of empty_vector_caller below.

struct ExitOnDestroy {
  ~ExitOnDestroy();
};

ExitOnDestroy::~ExitOnDestroy() { std::abort(); }

int use_after_delete_after_begin_and_clear_bad(
    std::vector<ExitOnDestroy>& values) {
  (void)values.begin();
  values.clear();
  int* p = new int(42);
  delete p;
  return *p;
}

// the use after delete is reported in the callee
int empty_vector_caller() {
  std::vector<ExitOnDestroy> empty;
  return use_after_delete_after_begin_and_clear_bad(empty);
}

} // namespace vector_clear_element_copy
