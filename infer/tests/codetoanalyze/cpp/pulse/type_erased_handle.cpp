/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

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
} // namespace type_erased_handle
