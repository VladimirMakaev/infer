/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <condition_variable>
#include <functional>
#include <map>
#include <mutex>
#include <string>
#include <utility>
#include <vector>

// Copies that are required although they look unnecessary, and the genuine
// unnecessary copies next to them that must still be reported.

namespace unnecessary_copy_required {

std::string make_name();
std::vector<std::string> make_names();
void consume_string(std::string s);
void read_string(const std::string& s);
void inspect(std::unique_lock<std::mutex>& lock);

template <class T>
struct LockedPtr {
  T* p;
  std::mutex* m;
  T* operator->() { return p; }
  T& operator*() { return *p; }
  ~LockedPtr() { m->unlock(); }
};

template <class T>
struct Guarded {
  T value;
  std::mutex m;
  LockedPtr<T> wlock() {
    m.lock();
    return LockedPtr<T>{&value, &m};
  }
  template <class F>
  std::string withWLock(F f) {
    auto locked = wlock();
    return f(*locked);
  }
};

struct State {
  std::string group;
};

struct View {
  State* state;
  std::string& group(); // declared only
};

struct Event {
  std::string group;
  int id;
};

void publish(const Event& e);

// ---------------------------------------------------------------- locks
struct Service {
  Guarded<State> state_;
  std::mutex mu_;
  std::mutex other_;
  std::condition_variable cv_;
  std::string current_;
  bool ready_;

  // the guard is a temporary, gone before the copy is read
  int temporary_guard_copy_read_after_release_ok() {
    std::string group = state_.wlock()->group;
    return group.size();
  }

  int unique_lock_copy_read_after_unlock_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    lock.unlock();
    return snap.size();
  }

  std::string unique_lock_copy_returned_after_unlock_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    lock.unlock();
    return snap;
  }

  int mutex_copy_read_after_unlock_ok() {
    mu_.lock();
    std::string snap = current_;
    mu_.unlock();
    return snap.size();
  }

  // waiting releases the lock and takes it again
  int copy_read_after_wait_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    cv_.wait(lock);
    return snap == current_ ? 0 : 1;
  }

  // the caller reads the returned copy after the guard has released the lock
  std::string get_current_under_lock_guard() {
    std::lock_guard<std::mutex> guard(mu_);
    return current_;
  }

  // the callback copies under the helper's lock; the caller reads the copy after
  std::string get_group_through_callback() {
    return state_.withWLock([](State& s) { return s.group; });
  }

  // read only while the lock is held: a reference would do
  int lock_guard_copy_read_under_lock_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::string text = current_;
    return text.size();
  }

  int named_guard_copy_read_in_block_bad() {
    int n = 0;
    {
      auto locked = state_.wlock();
      std::string group = locked->group;
      n = group.size();
    }
    return n;
  }

  int unique_lock_copy_read_under_lock_bad() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    return snap.size();
  }

  int mutex_copy_read_before_unlock_bad() {
    mu_.lock();
    std::string snap = current_;
    int n = snap.size();
    mu_.unlock();
    return n;
  }

  // the copy is made after the lock is released
  int copy_after_unlock_bad() {
    mu_.lock();
    ready_ = true;
    mu_.unlock();
    std::string snap = current_;
    return snap.size();
  }

  std::string copy_returned_under_lock_guard_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::string text = current_;
    return text;
  }

  // the local belongs to the procedure: holding a lock does not make it shared
  void argument_copy_of_local_under_lock_guard_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::string name = make_name();
    consume_string(name);
  }

  void argument_copy_of_local_under_unique_lock_bad() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string name = make_name();
    consume_string(name);
  }

  std::vector<Event> local_copied_into_returned_list_under_lock_guard_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    Event e{make_name(), 1};
    return {e};
  }

  // releasing another lock leaves the copy's lock held: the copy is a snapshot
  int snapshot_under_second_lock_ok() {
    std::unique_lock<std::mutex> unrelated(other_);
    std::unique_lock<std::mutex> held(mu_);
    unrelated.unlock();
    std::string snap = current_;
    held.unlock();
    return snap.size();
  }

  int snapshot_read_before_matching_unlock_bad() {
    std::unique_lock<std::mutex> unrelated(other_);
    std::unique_lock<std::mutex> held(mu_);
    unrelated.unlock();
    std::string snap = current_;
    int n = snap.size();
    held.unlock();
    return n;
  }

  // destroying the guard of another mutex releases only that mutex
  int snapshot_after_other_guard_destroyed_ok() {
    std::unique_lock<std::mutex> held(mu_);
    { std::lock_guard<std::mutex> inner(other_); }
    std::string snap = current_;
    held.unlock();
    return snap.size();
  }

  // a wait releases only the lock of the guard it is handed
  int copy_read_after_wait_on_other_guard_bad() {
    std::unique_lock<std::mutex> held(mu_);
    std::string snap = current_;
    std::unique_lock<std::mutex> other(other_);
    cv_.wait(other);
    return snap.size();
  }

  // a call handed the guard may unlock it, or wait on it
  int copy_read_after_guard_handed_over_ok() {
    std::unique_lock<std::mutex> held(mu_);
    std::string snap = current_;
    inspect(held);
    return snap.size();
  }

  // the guard that takes the lock over releases it
  int moved_guard_snapshot_ok() {
    std::unique_lock<std::mutex> first(mu_);
    std::string snap = current_;
    std::unique_lock<std::mutex> second(std::move(first));
    second.unlock();
    return snap.size();
  }

  // another name for the same mutex
  int alias_unlock_snapshot_ok() {
    std::mutex& m = mu_;
    m.lock();
    std::string snap = current_;
    mu_.unlock();
    return snap.size();
  }

  void release_mu() { mu_.unlock(); }

  // a call that receives the object holding the mutex may unlock it
  int unlock_through_helper_snapshot_ok() {
    mu_.lock();
    std::string snap = current_;
    release_mu();
    return snap.size();
  }

  std::unique_lock<std::mutex> acquire_lock() { return std::unique_lock<std::mutex>(mu_); }

  // a call named like a lock that returns a guard acquires the lock
  int guard_from_acquire_fn_snapshot_ok() {
    std::unique_lock<std::mutex> held = acquire_lock();
    std::string snap = current_;
    held.unlock();
    return snap.size();
  }

  int guard_from_acquire_fn_read_under_bad() {
    std::unique_lock<std::mutex> held = acquire_lock();
    std::string snap = current_;
    return snap.size();
  }

  // a local copy of shared state belongs to the procedure
  int copied_local_after_guard_bad() {
    std::string first = current_;
    std::string second = (static_cast<void>(std::lock_guard<std::mutex>{mu_}), first);
    return first.size() + second.size();
  }

  // a local container owns what its accessors return
  int local_map_value_after_guard_bad() {
    std::map<int, std::string> m;
    m[1] = make_name();
    std::string value = (static_cast<void>(std::lock_guard<std::mutex>{mu_}), m.at(1));
    return value.size();
  }

  void field_copy_from_local_map_under_lock_bad() {
    std::map<int, std::string> m;
    m[1] = make_name();
    std::lock_guard<std::mutex> guard(mu_);
    Event e{m.at(1), 1};
    publish(e);
  }

  // the guard does not lock until lock() is called
  int copy_before_deferred_lock_bad() {
    std::unique_lock<std::mutex> lock(mu_, std::defer_lock);
    std::string snap = current_;
    lock.lock();
    lock.unlock();
    return snap.size();
  }

  // the source belongs to the procedure: a reference to it would do after the guard is gone too
  int owned_copy_after_guard_bad() {
    std::string source = make_name();
    std::string local =
        (static_cast<void>(std::lock_guard<std::mutex>{mu_}), source);
    return local.size();
  }

  void argument_copy_of_alias_under_lock_guard_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::string name = make_name();
    std::string& alias = name;
    consume_string(alias);
  }

  void argument_copy_of_local_vector_element_under_lock_guard_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::vector<std::string> names = make_names();
    consume_string(names[0]);
  }

  // the accessor of a local view returns the state the lock protects
  void field_copy_from_accessor_under_lock_ok(View view) {
    auto locked = state_.wlock();
    Event e{view.group(), 1};
    publish(e);
  }

  // Without a lock the accessor's result looks owned by the local view.
  void FP_field_copy_from_accessor_ok(View view) {
    Event e{view.group(), 1};
    publish(e);
  }

  // an owned local can be moved into the field whether or not a lock is held
  void field_copy_from_owned_local_under_lock_bad() {
    auto locked = state_.wlock();
    std::string group = make_name();
    Event e{group, 1};
    publish(e);
  }

  // the local is a copy of shared state, but owned: both copies are unnecessary
  void field_copy_from_copied_local_bad() {
    std::string group = current_;
    Event e{group, 1};
    publish(e);
  }
};

int caller_of_locked_getter_ok(Service& s) {
  std::string c = s.get_current_under_lock_guard();
  return c.size();
}

int caller_of_with_lock_getter_ok(Service& s) {
  std::string c = s.get_group_through_callback();
  return c.size();
}

// ---------------------------------------------------------------- fields
struct Context {
  std::string trigger;
};

struct Entry {
  int key;
  Context* context;
  std::string reason;
};

struct Checkpoint {
  std::string reason;
  std::string trigger;
  int session;
};

void sink(const Checkpoint& c);
void sink_all(const std::vector<Checkpoint>& c);
Entry make_entry();
std::vector<Entry> make_entries();
Entry* find_entry(int key);

// the entry belongs to whoever answered the lookup: it cannot be moved from
void field_copy_from_looked_up_entry_ok(int key) {
  Entry* e = find_entry(key);
  Checkpoint c{e->reason, "x", 1};
  sink(c);
}

void field_copy_from_iterator_into_borrowed_container_ok(
    std::vector<Entry>& entries, int key) {
  auto entry = std::find_if(entries.begin(), entries.end(), [&](const Entry& e) {
    return e.key == key;
  });
  if (entry != entries.end()) {
    Checkpoint c{"x", entry->reason, 1};
    sink(c);
  }
}

struct Registry {
  Guarded<std::vector<Entry>> hosts_;
  std::mutex mu_;

  void field_copy_from_iterator_under_lock_ok(int key) {
    std::vector<Checkpoint> current;
    {
      auto entries = hosts_.wlock();
      auto entry = std::find_if(entries->begin(),
                                entries->end(),
                                [&](const Entry& e) { return e.key == key; });
      if (entry != entries->end() && entry->context != nullptr) {
        current.push_back(Checkpoint{entry->reason, entry->context->trigger, 1});
      }
    }
    sink_all(current);
  }

  void field_copy_from_looked_up_entry_under_lock_ok(int key) {
    mu_.lock();
    Entry* e = find_entry(key);
    Checkpoint c{e->reason, "x", 1};
    mu_.unlock();
    sink(c);
  }
};

void field_copy_from_element_of_borrowed_vector_ok(std::vector<Entry>& entries) {
  for (auto& e : entries) {
    Checkpoint c{e.reason, "x", 1};
    sink(c);
  }
}

void field_copy_from_local_bad() {
  Entry e = make_entry();
  Checkpoint c{e.reason, "x", 1};
  sink(c);
}

// the elements of a local vector belong to the procedure like the vector
void field_copy_from_element_of_local_vector_bad() {
  std::vector<Entry> entries = make_entries();
  for (auto& e : entries) {
    Checkpoint c{e.reason, "x", 1};
    sink(c);
  }
}

void field_copy_from_value_param_bad(Entry e) {
  Checkpoint c{e.reason, "x", 1};
  sink(c);
}

void field_copy_from_alias_of_value_param_bad(Entry e) {
  Entry& alias = e;
  Checkpoint c{alias.reason, "x", 1};
  sink(c);
}

void field_copy_from_iterator_into_local_container_bad(int key) {
  std::vector<Entry> entries;
  entries.push_back(make_entry());
  auto entry = std::find_if(entries.begin(), entries.end(), [&](const Entry& e) {
    return e.key == key;
  });
  if (entry != entries.end()) {
    Checkpoint c{entry->reason, "x", 1};
    sink(c);
  }
}

// ---------------------------------------------------------------- controls
struct Request {
  std::string base;
};
void send(Request r);

void source_dead_after_copy_bad() {
  std::string landing = make_name();
  Request r;
  r.base = landing;
  send(r);
}

void source_dead_after_intermediate_bad() {
  std::string device = make_name();
  consume_string(device);
}

void source_read_later_no_move_advice_ok() {
  std::string s = make_name();
  consume_string(s);
  read_string(s);
}

std::map<int, std::string> make_map();

void local_map_entry_dead_after_bad() {
  std::map<int, std::string> m = make_map();
  auto it = m.find(1);
  if (it != m.end()) {
    consume_string(it->second);
  }
}

int count_a(const std::string& s, int n) {
  int k = 0;
  for (int i = 0; i < n; i++) {
    if (s[i] == 'a') {
      k++;
    }
  }
  return k;
}

int copy_read_by_const_callee_with_loop_bad(const std::string& src, int n) {
  std::string snap = src;
  return count_a(snap, n);
}

struct Pending {
  std::map<int, int> pending_;

  int member_snapshot_then_parameter_callback_bad(
      const std::function<int(int)>& resolve) {
    const auto pending = pending_;
    int sum = 0;
    for (const auto& kv : pending) {
      sum += resolve(kv.first);
    }
    return sum;
  }
};

} // namespace unnecessary_copy_required
