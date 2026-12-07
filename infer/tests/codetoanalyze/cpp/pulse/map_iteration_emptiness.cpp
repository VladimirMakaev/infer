/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <climits>
#include <deque>
#include <list>
#include <map>
#include <memory>
#include <mutex>
#include <set>
#include <unordered_map>
#include <utility>
#include <vector>

namespace map_iteration_emptiness {

struct Pipe {
  void close();
};

struct Channel {
  std::shared_ptr<Pipe> pipe;
};

enum Kind { NONE = 0, LOCAL = 1 };

// shutdown() copies the pipes out of the map, clears it, then closes the
// copies. Its summary has a path for a map element whose pipe is null; that
// element exists only if the map is non-empty when the summary is applied.
struct Server {
  std::mutex mutex_;
  std::unordered_map<int, std::unique_ptr<Channel>> channels_;
  Kind kind_;

  bool shutdown() {
    std::vector<std::shared_ptr<Pipe>> copy;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      for (auto& entry : channels_) {
        copy.push_back(entry.second->pipe);
      }
      channels_.clear();
      kind_ = NONE;
    }
    for (auto& pipe : copy) {
      pipe->close();
    }
    return true;
  }

  bool init(int id);
};

struct Connection {
  Server server_;
  bool initialized_;
  int id_;

  bool shutdownHandler() {
    if (!server_.shutdown()) {
      return false;
    }
    initialized_ = false;
    return true;
  }

  bool ensureHandler() {
    if (initialized_) {
      return true;
    }
    shutdownHandler();
    initialized_ = true;
    return server_.init(id_);
  }

  // the second shutdown(), reached through ensureHandler(), iterates the map
  // the first one cleared: there is no element, hence no null pipe
  int reset_after_clear_ok() {
    if (initialized_ && !shutdownHandler()) {
      return 0;
    }
    if (!ensureHandler()) {
      return 0;
    }
    return id_;
  }
};

int reset_after_clear_free_ok(Connection& c) {
  if (c.initialized_ && !c.shutdownHandler()) {
    return 0;
  }
  if (!c.ensureHandler()) {
    return 0;
  }
  return c.id_;
}

void shutdown_twice_ok(Server& s) {
  s.shutdown();
  s.shutdown();
}

// a cleared map still has the path through shutdown() that iterates nothing,
// so what follows the call stays reachable
void shutdown_cleared_then_use_after_delete_bad(Server& s) {
  s.channels_.clear();
  s.shutdown();
  int* p = new int(0);
  delete p;
  *p = 1;
}

// a null pipe really stored in the map is closed by the first call
void null_pipe_in_map_bad(Server& s) {
  std::unique_ptr<Channel> channel(new Channel());
  s.channels_.clear();
  s.channels_.emplace(1, std::move(channel));
  s.shutdown();
}

// a null pushed into a vector and read back through iteration
void null_pushed_then_iterated_bad() {
  std::vector<std::shared_ptr<Pipe>> pipes;
  pipes.push_back(nullptr);
  for (auto& pipe : pipes) {
    pipe->close();
  }
}

// --- an iterator that is not end() shows the container was not empty only while it still names
// the element it was obtained at ---

using IntMap = std::map<int, int>;

int read_if_not_end(IntMap& m, int* p) {
  auto it = m.begin();
  if (it != m.end()) {
    return *p;
  }
  return 0;
}

int empty_map_read_if_not_end_ok() {
  IntMap m;
  return read_if_not_end(m, nullptr);
}

int nonempty_map_read_if_not_end_bad() {
  IntMap m;
  m.emplace(1, 1);
  return read_if_not_end(m, nullptr);
}

int read_if_copy_not_end(IntMap& m, int* p) {
  auto it = m.begin();
  auto copy = it;
  if (copy != m.end()) {
    return *p;
  }
  return 0;
}

int empty_map_read_if_copy_not_end_ok() {
  IntMap m;
  return read_if_copy_not_end(m, nullptr);
}

// The past-the-end iterator of an empty container survives an insertion, and
// stepping it back then names the inserted element.

int step_back_after_insert(IntMap& m, int* p) {
  auto it = m.begin();
  m.emplace(INT_MIN, 1);
  --it;
  if (it != m.end()) {
    return *p;
  }
  return 0;
}

int empty_map_insert_then_step_back_bad() {
  IntMap m;
  return step_back_after_insert(m, nullptr);
}

int step_back_after_insert_before(std::list<int>& l, int* p) {
  auto it = l.cbegin();
  l.insert(it, 1);
  --it;
  if (it != l.cend()) {
    return *p;
  }
  return 0;
}

int empty_list_insert_then_step_back_bad() {
  std::list<int> l;
  return step_back_after_insert_before(l, nullptr);
}

int postfix_step_back_after_insert(std::set<int>& s, int* p) {
  auto it = s.lower_bound(INT_MAX);
  s.insert(0);
  it--;
  if (it == s.end()) {
    return 0;
  }
  return *p;
}

int empty_set_insert_then_step_back_bad() {
  std::set<int> s;
  return postfix_step_back_after_insert(s, nullptr);
}

int step_back_after_find(IntMap& m, int key, int* p) {
  auto it = m.find(key);
  m.emplace(key - 1, 1);
  --it;
  if (it != m.end()) {
    return *p;
  }
  return 0;
}

int empty_map_find_then_step_back_bad() {
  IntMap m;
  return step_back_after_find(m, 1, nullptr);
}

int step_back_after_equal_range(IntMap& m, int key, int* p) {
  auto it = m.equal_range(key).second;
  m.emplace(key - 1, 1);
  --it;
  if (it != m.end()) {
    return *p;
  }
  return 0;
}

int empty_map_equal_range_then_step_back_bad() {
  IntMap m;
  return step_back_after_equal_range(m, 1, nullptr);
}

// An iterator reassigned, directly or by a callee, to an element of another
// container.

void assign_iterator(IntMap::iterator& to, const IntMap::iterator& from) {
  to = from;
}

int read_after_assign_in_callee(IntMap& first, IntMap& second, int* p) {
  auto it = first.begin();
  const auto replacement = second.begin();
  assign_iterator(it, replacement);
  if (it != second.end()) {
    return *p;
  }
  return 0;
}

int empty_map_assign_in_callee_bad() {
  IntMap first;
  IntMap second;
  second.emplace(1, 1);
  return read_after_assign_in_callee(first, second, nullptr);
}

int read_after_assign(IntMap& first, IntMap& second, int* p) {
  auto it = first.begin();
  it = second.begin();
  if (it != second.end()) {
    return *p;
  }
  return 0;
}

int empty_map_assign_bad() {
  IntMap first;
  IntMap second;
  second.emplace(1, 1);
  return read_after_assign(first, second, nullptr);
}

// A size the model no longer keeps exact says nothing about emptiness: the
// iterator of an assignment helper, a splice, a swap and a move assignment
// each leave a container with elements whose model size was 0.

using IntList = std::list<int>;
using IntDeque = std::deque<int>;

void assign_list_iterator(IntList::iterator& out, const IntList::iterator& in) {
  out = in;
}

void assign_deque_iterator(IntDeque::iterator& out,
                           const IntDeque::iterator& in) {
  out = in;
}

int list_rebind(IntList& c, int* p) {
  auto it = c.begin();
  c.insert(c.end(), 1);
  const auto fresh = c.begin();
  assign_list_iterator(it, fresh);
  return it != c.end() ? *p : 0;
}

int list_rebind_bad() {
  IntList c;
  return list_rebind(c, nullptr);
}

int deque_rebind(IntDeque& c, int* p) {
  auto it = c.begin();
  c.push_back(1);
  const auto fresh = c.begin();
  assign_deque_iterator(it, fresh);
  return it != c.end() ? *p : 0;
}

int deque_rebind_bad() {
  IntDeque c;
  return deque_rebind(c, nullptr);
}

int list_splice(IntList& c, IntList& donor, int* p) {
  c.splice(c.end(), donor);
  return c.begin() != c.end() ? *p : 0;
}

int list_splice_bad() {
  IntList c;
  IntList donor;
  donor.insert(donor.end(), 1);
  return list_splice(c, donor, nullptr);
}

int map_swap(IntMap& c, IntMap& donor, int* p) {
  c.swap(donor);
  return c.begin() != c.end() ? *p : 0;
}

int map_swap_bad() {
  IntMap c;
  IntMap donor;
  donor.emplace(1, 1);
  return map_swap(c, donor, nullptr);
}

int map_move_from(IntMap& c, IntMap& donor, int* p) {
  c = std::move(donor);
  return c.begin() != c.end() ? *p : 0;
}

int map_move_from_bad() {
  IntMap c;
  IntMap donor;
  donor.emplace(1, 1);
  return map_move_from(c, donor, nullptr);
}

} // namespace map_iteration_emptiness
