/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

// A C struct with a `void*` field and a C function that only reads it, as `struct iovec` and
// `writev`.
extern "C" {
struct io_vector {
  void* base;
  unsigned long length;
};
long write_vectors(int fd, const struct io_vector* vectors, int count);
}

// A handle that erases the type of the object it points to, given to code Pulse does not see.
namespace type_erased_handle {

struct Settings {
  bool enabled = false;
  std::string label;
};

struct Handle {
  void* object;
  ~Handle() = default;
};

// Defined elsewhere: they fill the object the handle points to. The handle is passed by reference
// to const or by value, but the object is not const, so the calls may write it.
void load_through(const Handle& handle, const char* source);
void load_by_value(Handle handle, const char* source);

void read_settings(const char* source, Settings& settings) {
  Handle handle{&settings};
  load_through(handle, source);
}

struct Outcome {
  std::string label;
};

void publish(const Outcome& outcome);

// The path where the loaded settings are enabled stays reachable, and the copy on it is reported.
void copy_after_load_through_handle_bad(const char* source) {
  Settings settings;
  read_settings(source, settings);
  if (!settings.enabled) {
    return;
  }
  Outcome outcome{settings.label};
  publish(outcome);
}

void copy_after_load_by_value_bad(const char* source) {
  Settings settings;
  load_by_value(Handle{&settings}, source);
  if (!settings.enabled) {
    return;
  }
  Outcome outcome{settings.label};
  publish(outcome);
}

// Typed and const handles say what the callee may do with the object: nothing is written.
struct TypedView {
  const Settings* settings;
};

struct ConstHandle {
  const void* object;
};

void read_typed(const TypedView& view);
void read_erased(ConstHandle handle);

void typed_view_keeps_contents_ok() {
  Settings settings;
  read_typed(TypedView{&settings});
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

void const_handle_keeps_contents_ok() {
  Settings settings;
  read_erased(ConstHandle{&settings});
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

// Views whose destructor runs with no call that could write through them: nothing changes.
struct Cell {
  int flag;
  int* pointer;
};

struct ReadOnlyView {
  const Cell* cell;
  ~ReadOnlyView() = default;
};

void read_only_view_ok(Cell& external) {
  external.flag = 0;
  {
    ReadOnlyView view{&external};
    if (view.cell->flag != 0) {
      return;
    }
  }
  if (external.flag != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void known_null_after_view_bad(Cell& external) {
  external.pointer = nullptr;
  { ReadOnlyView view{&external}; }
  *external.pointer = 1;
}

void allocation_behind_view_leaks_bad(Cell& external) {
  external.pointer = new int(42);
  { ReadOnlyView view{&external}; }
  external.pointer = nullptr;
}

void release_view(const Cell& external) { ReadOnlyView view{&external}; }

void caller_allocation_leaks_bad() {
  Cell* external = new Cell{0, nullptr};
  release_view(*external);
}

struct Allocation {
  Cell member;
};

void allocation_behind_interior_view_leaks_bad() {
  Allocation* outer = new Allocation{{0, static_cast<int*>(std::malloc(sizeof(int)))}};
  { ReadOnlyView view{&outer->member}; }
  delete outer;
}

struct Backlink {
  int* local_or_member;
};

struct LinkView {
  const Backlink* link;
  ~LinkView() = default;
};

void stack_reachable_through_view_ok(Backlink& external) {
  int local = 0;
  external.local_or_member = &local;
  { LinkView view{&external}; }
  if (local != 0) {
    int* p = nullptr;
    *p = 1;
  }
  external.local_or_member = nullptr;
}

struct IntView {
  const int* target;
  ~IntView() = default;
};

struct Pair {
  int first;
  int second;
};

void view_over_local_member_ok() {
  Pair pair{0, 0};
  { IntView view{&pair.second}; }
  if (pair.second != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void view_over_own_allocation_ok() {
  int* value = new int(0);
  { IntView view{value}; }
  if (*value != 0) {
    int* p = nullptr;
    *p = 1;
  }
  delete value;
}

// Filling an object does not free it, here or in a caller.
void heap_object_filled_through_handle_leaks_bad(const char* source) {
  Settings* settings = new Settings;
  load_through(Handle{settings}, source);
}

void fill_settings(Settings* settings, const char* source) {
  load_through(Handle{settings}, source);
}

void heap_object_filled_in_callee_leaks_bad(const char* source) {
  Settings* settings = new Settings;
  fill_settings(settings, source);
}

// A member function declared const says what the call does to what the handle holds.
struct Storage {
  void* data;
  int size() const;
};

void storage_after_const_member_call_leaks_bad() {
  Storage storage{std::malloc(8)};
  storage.size();
}

// A C function reads what it gets through a pointer to const, `void*` fields included.
void buffer_sent_by_c_function_leaks_bad(int fd) {
  io_vector vector{std::malloc(16), 16};
  write_vectors(fd, &vector, 1);
}

void send_payload(int fd, void* payload) {
  io_vector vector{payload, 8};
  write_vectors(fd, &vector, 1);
}

void payload_sent_by_callee_leaks_bad(int fd) {
  void* payload = std::malloc(8);
  send_payload(fd, payload);
}

void flag_sent_by_c_function_stays_false_ok(int fd) {
  bool done = false;
  io_vector vector{&done, sizeof done};
  write_vectors(fd, &vector, 1);
  if (done) {
    int* p = nullptr;
    *p = 1;
  }
}

void null_field_sent_by_c_function_bad(int fd) {
  Cell cell{0, nullptr};
  io_vector vector{&cell, sizeof cell};
  write_vectors(fd, &vector, 1);
  *cell.pointer = 1;
}
} // namespace type_erased_handle
