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
#include <memory>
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

// a guard whose code is visible: it locks in its constructor and unlocks in unlock()
template <class T>
struct Synced {
  struct Locked {
    Synced* parent;
    explicit Locked(Synced* p) : parent(p) { parent->m.lock(); }
    ~Locked() {
      if (parent != nullptr) {
        parent->m.unlock();
      }
    }
    T* operator->() const { return &parent->value; }
    void unlock() {
      parent->m.unlock();
      parent = nullptr;
    }
  };
  Locked wlock() { return Locked(this); }
  std::mutex m;
  T value;
};

void global_lock();
void global_unlock();
std::string g_state;
std::mutex g_mu;
void unlock_global() { g_mu.unlock(); }
void run_callback(std::function<void()> f);
template <class F>
void run_template(F f) {
  f();
}
void helper(int x);

struct Unlocker {
  std::unique_lock<std::mutex>& lock;
  void run() { lock.unlock(); }
};

struct HeldLock {
  std::unique_lock<std::mutex> lock;
};

struct Index {
  std::map<int, std::string> by_id;
};
Index build_index();

// ---------------------------------------------------------------- locks
struct Service {
  Guarded<State> state_;
  Synced<State> synced_;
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

  int visible_guard_unlocked_snapshot_ok() {
    auto locked = synced_.wlock();
    std::string group = locked->group;
    locked.unlock();
    return group.size();
  }

  // a lock function without arguments, and its unlock
  int global_lock_function_snapshot_ok() {
    global_lock();
    std::string snap = g_state;
    global_unlock();
    return snap.size();
  }

  // any callee may unlock a global mutex
  int global_mutex_unlocked_by_helper_snapshot_ok() {
    g_mu.lock();
    std::string snap = g_state;
    unlock_global();
    return snap.size();
  }

  // a closure or another object that holds the guard may release it
  int closure_unlocks_guard_snapshot_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    auto release = [&lock] { lock.unlock(); };
    release();
    return snap.size();
  }

  int callback_unlocks_guard_snapshot_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    run_callback([&lock] { lock.unlock(); });
    return snap.size();
  }

  int template_callback_unlocks_guard_snapshot_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    run_template([&lock] { lock.unlock(); });
    return snap.size();
  }

  int unlocker_snapshot_ok() {
    std::unique_lock<std::mutex> lock(mu_);
    std::string snap = current_;
    Unlocker u{lock};
    u.run();
    return snap.size();
  }

  // the destructor of an aggregate releases the guard it holds
  int aggregate_guard_snapshot_ok() {
    std::string snap =
        (static_cast<void>(HeldLock{std::unique_lock<std::mutex>(mu_)}), current_);
    return snap.size();
  }

  // a call that cannot reach the guard or the mutex leaves the lock held
  int unrelated_call_read_under_lock_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::string text = current_;
    helper(1);
    return text.size();
  }

  int mutex_copy_read_before_unlock_across_call_bad() {
    mu_.lock();
    std::string snap = current_;
    helper(2);
    int n = snap.size();
    mu_.unlock();
    return n;
  }

  int unlocked_size() const; // not an unlock

  int unlocked_named_call_read_under_lock_bad() {
    std::lock_guard<std::mutex> guard(mu_);
    std::string text = current_;
    int n = unlocked_size();
    return text.size() + n;
  }

  // a container in a field of an owned object owns what its accessors return
  int local_struct_map_after_guard_bad() {
    Index index = build_index();
    std::string text =
        (static_cast<void>(std::lock_guard<std::mutex>{mu_}), index.by_id.at(1));
    return text.size();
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

// ---------------------------------------------------------------- shared pointers
struct Shared {
  std::string name;
  std::mutex mu;
};

std::shared_ptr<Shared> find_shared(int id);
std::vector<std::unique_ptr<Shared>> make_owned();

struct Session {
  std::shared_ptr<Shared> shared;
  const std::string& name() const; // declared only
};

Session open_session();

// the pointee of a local shared pointer can be shared
int shared_pointer_snapshot_ok() {
  std::shared_ptr<Shared> s = find_shared(1);
  std::unique_lock<std::mutex> lock(s->mu);
  std::string snap = s->name;
  lock.unlock();
  return snap.size();
}

int shared_pointer_snapshot_assigned_in_block_ok() {
  std::shared_ptr<Shared> s = find_shared(1);
  std::string snap;
  {
    std::unique_lock<std::mutex> lock(s->mu);
    snap = s->name;
  }
  return snap.size();
}

// a value whose only pointer is in a shared pointer field is a handle
int session_snapshot_ok() {
  Session s = open_session();
  std::unique_lock<std::mutex> lock(s.shared->mu);
  std::string snap = s.name();
  lock.unlock();
  return snap.size();
}

int shared_pointer_read_under_lock_bad() {
  std::shared_ptr<Shared> s = find_shared(1);
  std::unique_lock<std::mutex> lock(s->mu);
  std::string text = s->name;
  return text.size();
}

// a unique pointer owns its pointee, also as the element of a container
int owned_element_after_guard_bad(std::mutex& mu) {
  std::vector<std::unique_ptr<Shared>> owned = make_owned();
  std::string text =
      (static_cast<void>(std::lock_guard<std::mutex>{mu}), owned[0]->name);
  return text.size();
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

Entry& entry_at(int key);

struct Snapshot {
  Entry entry;
  int key;
};

// the entry belongs to whoever returned the reference
Snapshot field_copy_from_returned_reference_ok(int key) {
  Snapshot s{entry_at(key), key};
  return s;
}

Snapshot field_copy_from_owned_entry_bad(int key) {
  Entry e = make_entry();
  Snapshot s{e, key};
  return s;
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

// ---------------------------------------------------------------- not handled yet
struct Named {
  std::string name;
  std::function<std::string()> make;
};

// The closure that captures the source by value is built after the field is copied from it, so
// moving the source into the field would leave the capture empty.
Named FP_captured_after_field_copy_ok() {
  std::string name = make_name();
  Named n{name, [name]() { return name; }};
  return n;
}

Named field_copy_without_later_capture_bad() {
  std::string name = make_name();
  Named n{name, []() { return std::string(); }};
  return n;
}

struct Message {
  std::string body;
  std::vector<std::string> tags;
};

Message make_message();
void sink_message(const Message& m);
void drain(Message& m) { consume_string(std::move(m.body)); }

// The callee moves a member out of the copy, which is not taken as a change of the copy.
void FP_copy_drained_by_callee_ok() {
  Message original = make_message();
  Message drained = original;
  drain(drained);
  sink_message(original);
}

void copy_not_changed_bad() {
  Message original = make_message();
  Message other = original;
  sink_message(other);
  sink_message(original);
}

} // namespace unnecessary_copy_required
