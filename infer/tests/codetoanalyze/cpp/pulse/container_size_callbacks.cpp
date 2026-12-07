/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <deque>
#include <list>
#include <map>
#include <memory>
#include <vector>

namespace container_size_callbacks {

// A model of a container operation does not run the comparator, nor the
// constructor or destructor of an element, and that code can add to another
// container: a cleared or new one then holds elements although the model's
// size says 0. Each _bad case reads through a null pointer only when such a
// container is not empty, which it is not. The _ok cases show that a container
// the skipped code does not reach keeps its empty size, including when the
// elements have a virtual destructor.

template <class Container>
int read_for_each(Container& values, int* pointer) {
  int sum = 0;
  for (auto it = values.begin(); it != values.end(); ++it) {
    sum += *pointer;
  }
  return sum;
}

struct CompareAndAppend {
  std::list<int>* target;
  bool operator()(int a, int b) const {
    target->push_back(1);
    return a < b;
  }
};

struct AppendOnConstruction {
  explicit AppendOnConstruction(std::list<int>& target) { target.push_back(1); }
};

struct AppendOnDestruction {
  std::deque<int>* target;
  explicit AppendOnDestruction(std::deque<int>* target) : target(target) {}
  ~AppendOnDestruction() { target->push_back(1); }
};

int comparator_appends(int* pointer) {
  std::list<int> target;
  std::map<int, int, CompareAndAppend> values(CompareAndAppend{&target});
  values.emplace(1, 0);
  values.emplace(2, 0);
  return read_for_each(target, pointer);
}

int comparator_appends_bad() { return comparator_appends(nullptr); }

int element_constructor_appends(int* pointer) {
  std::list<int> target;
  std::deque<AppendOnConstruction> values;
  values.emplace_back(target);
  return read_for_each(target, pointer);
}

int element_constructor_appends_bad() {
  return element_constructor_appends(nullptr);
}

int element_destructor_appends(int* pointer) {
  std::deque<int> target;
  std::deque<AppendOnDestruction> values;
  values.emplace_back(&target);
  values.clear();
  return read_for_each(target, pointer);
}

int element_destructor_appends_bad() {
  return element_destructor_appends(nullptr);
}

// the state the skipped code reaches was captured before the target was
// cleared

int comparator_appends_after_clear(int* pointer) {
  std::list<int> target;
  std::map<int, int, CompareAndAppend> values(CompareAndAppend{&target});
  target.clear();
  values.emplace(1, 0);
  values.emplace(2, 0);
  return read_for_each(target, pointer);
}

int comparator_appends_after_clear_bad() {
  return comparator_appends_after_clear(nullptr);
}

int lookup_comparator_appends(int* pointer) {
  std::list<int> target;
  std::map<int, int, CompareAndAppend> values(CompareAndAppend{&target});
  values.emplace(1, 0);
  target.clear();
  values.find(2);
  return read_for_each(target, pointer);
}

int lookup_comparator_appends_bad() {
  return lookup_comparator_appends(nullptr);
}

int element_destructor_appends_after_clear(int* pointer) {
  std::deque<int> target;
  std::deque<AppendOnDestruction> values;
  values.emplace_back(&target);
  target.clear();
  values.clear();
  return read_for_each(target, pointer);
}

int element_destructor_appends_after_clear_bad() {
  return element_destructor_appends_after_clear(nullptr);
}

int container_destructor_appends(int* pointer) {
  std::deque<int> target;
  {
    std::deque<AppendOnDestruction> values;
    values.emplace_back(&target);
    target.clear();
  }
  return read_for_each(target, pointer);
}

int container_destructor_appends_bad() {
  return container_destructor_appends(nullptr);
}

// the skipped code runs in a callee, and reaches the target through state the
// callee does not look into

struct Holder {
  std::list<int>* target;
};

struct AppendThroughHolder {
  explicit AppendThroughHolder(Holder& holder) { holder.target->push_back(1); }
};

void add_through_holder(std::deque<AppendThroughHolder>& values,
                        Holder& holder) {
  values.emplace_back(holder);
}

int element_constructor_appends_in_callee(int* pointer) {
  std::list<int> target;
  Holder holder{&target};
  std::deque<AppendThroughHolder> values;
  add_through_holder(values, holder);
  return read_for_each(target, pointer);
}

int element_constructor_appends_in_callee_bad() {
  return element_constructor_appends_in_callee(nullptr);
}

void insert_two(std::map<int, int, CompareAndAppend>& values) {
  values.emplace(1, 0);
  values.emplace(2, 0);
}

int comparator_appends_in_callee(int* pointer) {
  std::list<int> target;
  std::map<int, int, CompareAndAppend> values(CompareAndAppend{&target});
  target.clear();
  insert_two(values);
  return read_for_each(target, pointer);
}

int comparator_appends_in_callee_bad() {
  return comparator_appends_in_callee(nullptr);
}

void clear_values(std::deque<AppendOnDestruction>& values) { values.clear(); }

int element_destructor_appends_in_callee(int* pointer) {
  std::deque<int> target;
  std::deque<AppendOnDestruction> values;
  values.emplace_back(&target);
  target.clear();
  clear_values(values);
  return read_for_each(target, pointer);
}

int element_destructor_appends_in_callee_bad() {
  return element_destructor_appends_in_callee(nullptr);
}

int vector_element_constructor_appends(int* pointer) {
  std::list<int> target;
  std::vector<AppendOnConstruction> values;
  values.emplace_back(target);
  return read_for_each(target, pointer);
}

int vector_element_constructor_appends_bad() {
  return vector_element_constructor_appends(nullptr);
}

// controls

int direct_append_bad() {
  std::list<int> target;
  target.push_back(1);
  return read_for_each(target, nullptr);
}

int cleared_without_callbacks_ok() {
  std::list<int> target;
  target.push_back(1);
  target.clear();
  return read_for_each(target, nullptr);
}

struct Counted {
  explicit Counted(int value) : value(value) {}
  ~Counted() { value = 0; }
  int value;
};

int callbacks_reaching_nothing_ok() {
  std::list<int> target;
  target.push_back(1);
  target.clear();
  std::deque<Counted> values;
  values.emplace_back(1);
  values.clear();
  return read_for_each(target, nullptr);
}

struct Channel {
  virtual ~Channel() = default;
  virtual void close() = 0;
};

int polymorphic_destructors_reaching_nothing_ok() {
  std::map<int, std::shared_ptr<Channel>> channels;
  channels.emplace(1, nullptr);
  std::vector<std::shared_ptr<Channel>> copy;
  for (auto& entry : channels) {
    copy.push_back(entry.second);
  }
  channels.clear();
  copy.clear();
  return read_for_each(channels, nullptr);
}

} // namespace container_size_callbacks
