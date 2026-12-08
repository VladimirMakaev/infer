/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <filesystem>
#include <functional>
#include <mutex>
#include <optional>
#include <string>
#include <vector>

// Research probe: copies that are required although neither the copy nor its source is written
// in a way the unnecessary-copy checker sees. Every *_ok function holds a required copy (a report
// there is a false positive); every *_bad function holds a copy that a reference or a move could
// replace, the true-positive control that must keep its report.

namespace unnecessary_copy_required {

struct Record {
  std::string name;
  std::vector<int> values;
};

Record make_record();
std::string make_text();
std::vector<Record> make_records();
std::optional<Record> maybe_record();
void consume_text(std::string s);
void consume_record(Record r);
std::size_t observe(const std::string& s);
void sink(const Record& r);

// A. the source is read again by the next iteration of the loop that copies it

std::size_t loop_copies_each_iteration_ok(int n) {
  std::string text = make_text();
  for (int i = 0; i < n; i++) {
    consume_text(text);
  }
  return 0;
}

std::size_t last_copy_after_loop_bad(int n) {
  std::string text = make_text();
  std::size_t total = 0;
  for (int i = 0; i < n; i++) {
    total += observe(text);
  }
  consume_text(text);
  return total;
}

// B. the source is captured by value in a later initializer of the same aggregate

struct Entry {
  std::string name;
  std::function<std::string()> make;
};

Entry captured_after_field_copy_ok() {
  std::string name = make_text();
  Entry e{name, [name]() { return name; }};
  return e;
}

Entry field_copy_without_later_capture_bad() {
  std::string name = make_text();
  Entry e{name, []() { return std::string(); }};
  return e;
}

// C. the copy is read after a lock that protected its source is released

struct Guarded {
  std::mutex mutex;
  std::string value;
};

template <class T>
struct Synchronized {
  struct LockedPtr {
    T* ptr;
    T* operator->() const { return ptr; }
    void unlock();
  };
  LockedPtr wlock();
};

std::size_t copy_under_unique_lock_read_after_unlock_ok(Guarded& g) {
  std::unique_lock<std::mutex> lock(g.mutex);
  std::string snapshot = g.value;
  lock.unlock();
  return observe(snapshot);
}

std::size_t copy_under_wlock_read_after_unlock_ok(Synchronized<Record>& s) {
  auto locked = s.wlock();
  std::string snapshot = locked->name;
  locked.unlock();
  return observe(snapshot);
}

std::size_t copy_under_lock_method_read_after_unlock_ok(Guarded& g) {
  g.mutex.lock();
  std::string snapshot = g.value;
  g.mutex.unlock();
  return observe(snapshot);
}

std::size_t copy_without_lock_bad(Guarded& g) {
  std::string snapshot = g.value;
  return observe(snapshot);
}

// D. the source is a member of a temporary that dies at the end of the full-expression

struct PathLike {
  std::string text;
  PathLike& replace_suffix(const char* suffix) {
    text += suffix;
    return *this;
  }
};

PathLike make_path();

std::size_t copy_from_member_of_temporary_ok() {
  PathLike p = make_path().replace_suffix(".x");
  return p.text.size();
}

std::size_t copy_from_value_of_temporary_optional_ok() {
  Record r = maybe_record().value();
  return r.name.size();
}

std::size_t copy_from_named_local_bad() {
  PathLike source = make_path();
  PathLike p = source;
  return p.text.size() + source.text.size();
}

// E. a conditional with an lvalue arm and a prvalue arm: a reference would still copy

struct Config {
  std::string path;
};

std::size_t conditional_mixed_category_ok(const Config& c, bool fresh) {
  std::string p = fresh ? make_text() : c.path;
  return p.size();
}

std::size_t conditional_both_lvalues_bad(const Config& c, const Config& d, bool first) {
  std::string p = first ? c.path : d.path;
  return p.size();
}

// F. the copy itself is changed after the copy

struct Key {
  std::string name;
  unsigned options;
  void set_option(unsigned bit);
};

Key make_key();
void use_key(const Key& k);

void copy_changed_by_unknown_method_ok() {
  Key base = make_key();
  Key k = base;
  k.set_option(4);
  use_key(k);
  use_key(base);
}

void copy_changed_by_field_write_ok() {
  Key base = make_key();
  Key k = base;
  k.options |= 4;
  use_key(k);
  use_key(base);
}

void copy_changed_on_one_branch_ok(bool b) {
  Key base = make_key();
  Key k = base;
  if (b) {
    k.options = 0;
  }
  use_key(k);
  use_key(base);
}

void drain(Record& r) { consume_text(std::move(r.name)); }

void copy_drained_by_callee_ok() {
  Record snapshot = make_record();
  Record control = snapshot;
  drain(control);
  sink(snapshot);
}

void copy_not_changed_bad() {
  Key base = make_key();
  Key k = base;
  use_key(k);
  use_key(base);
}

// G. the source is replaced, erased or moved from while the copy is still read

std::size_t source_container_reassigned_ok() {
  std::vector<Record> poses = make_records();
  Record nominal = poses[0];
  poses = make_records();
  return nominal.name.size() + poses.size();
}

std::size_t element_copied_then_erased_ok() {
  std::vector<Record> items = make_records();
  std::string id = items[0].name;
  items.erase(items.begin());
  return observe(id) + items.size();
}

std::size_t optional_value_copied_then_optional_moved_ok() {
  std::optional<Record> pending = maybe_record();
  if (!pending) {
    return 0;
  }
  Record r = *pending;
  std::optional<Record> queued = std::move(pending);
  return r.name.size() + (queued ? 1 : 0);
}

std::size_t element_copied_then_unrelated_append_bad() {
  std::vector<Record> items = make_records();
  std::vector<Record> others = make_records();
  std::string id = items[0].name;
  others.push_back(make_record());
  return observe(id) + items.size() + others.size();
}

// H. the source is read later through a by-reference capture run at scope exit, through another
// path to the same object, or by a later copy into another owner

struct ScopeExit {
  std::function<void()> f;
  ~ScopeExit() { f(); }
};

void moved_while_scope_guard_reads_it_ok() {
  Record device = make_record();
  ScopeExit guard{[&device]() { sink(device); }};
  consume_record(device);
}

std::size_t moved_through_pointer_read_through_container_ok() {
  std::vector<Record> joints = make_records();
  Record* root = &joints[0];
  consume_record(*root);
  return joints[0].name.size();
}

struct Ticket {
  Record operation;
};

Ticket first_copy_ok_second_copy_bad() {
  Record operation = make_record();
  consume_record(operation);
  Ticket t;
  t.operation = operation;
  return t;
}

void no_later_reader_bad() {
  Record device = make_record();
  consume_record(device);
}

// I. the source is owned elsewhere: a reference returned by a call

Record& lookup(int id);

struct Scene {
  Record anchor;
  int id;
};

Scene field_from_returned_reference_ok(int id) {
  Scene s{lookup(id), id};
  return s;
}

Scene field_from_owned_local_bad(int id) {
  Record anchor = make_record();
  Scene s{anchor, id};
  return s;
}

// J. snapshots taken before callbacks that may change the source (pending callback fix)

struct Notifier {
  std::vector<std::function<void()>> listeners;
  std::function<void()> on_press;

  void notify_snapshot_ok() {
    std::vector<std::function<void()>> snapshot = listeners;
    for (auto& l : snapshot) {
      l();
    }
  }

  void press_snapshot_ok() {
    std::function<void()> handler = on_press;
    handler();
  }

  std::size_t count_snapshot_bad() {
    std::vector<std::function<void()>> snapshot = listeners;
    return snapshot.size();
  }
};

// D'. as D, with the standard library's own reference-returning member on a temporary

std::size_t copy_from_library_member_of_temporary_ok() {
  std::filesystem::path p = std::filesystem::path(make_text()).replace_extension(".x");
  return p.native().size();
}

} // namespace unnecessary_copy_required
