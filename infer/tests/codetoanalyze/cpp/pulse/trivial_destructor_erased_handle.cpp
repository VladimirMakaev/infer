/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

// A handle lends an object of any type through a non-const void* field, and code that Pulse has no
// summary for fills the object through it. An argument given by value or by reference to const is
// not havoc'd, so the object would keep its old contents, and every path that needs the new ones
// would be lost. When the handle's trivial destructor runs, the object gets the effect of an
// unknown call on a pointer to it; without such a call, destroying a handle changes nothing.

namespace trivial_destructor_erased_handle {

struct Settings {
  bool enabled = false;
  std::string title;
  std::string body;
};

struct Handle {
  void* object;
  ~Handle() noexcept = default;
};

// Defined elsewhere: they fill the object the handle points to.
bool read_by_value(Handle handle, const char* text);
bool read_by_const_ref(const Handle& handle, const char* text);

struct Node {
  const Node* child;
  bool flag;
};

// Cut at its recursive call: an object node only recurses, and only a leaf writes.
void read_tree(Handle handle, const Node& node) {
  if (node.child != nullptr) {
    read_tree(handle, *node.child);
    return;
  }
  static_cast<Settings*>(handle.object)->enabled = node.flag;
}

// The call that lends the object is in a callee with a body.
bool read_forwarded(Handle handle, const char* text) { return read_by_value(handle, text); }

bool load_by_value(const char* text, Settings& out) {
  Handle handle{&out};
  return read_by_value(handle, text);
}

bool load_by_const_ref(const char* text, Settings& out) {
  Handle handle{&out};
  return read_by_const_ref(handle, text);
}

// A document is an object, so the top-level read always recurses.
bool load_tree(const Node& root, Settings& out) {
  if (root.child == nullptr) {
    return false;
  }
  Handle handle{&out};
  read_tree(handle, root);
  return true;
}

bool load_forwarded(const char* text, Settings& out) {
  Handle handle{&out};
  return read_forwarded(handle, text);
}

struct Banner {
  std::string title;
};

void show(const Banner& banner);
void log_settings(const Settings& settings);

void copy_on_enabled_after_load_by_value_bad(const char* text) {
  Settings settings;
  if (!load_by_value(text, settings)) {
    return;
  }
  if (settings.enabled) {
    Banner banner{settings.title};
    show(banner);
  }
}

void copy_on_enabled_after_load_by_const_ref_bad(const char* text) {
  Settings settings;
  if (!load_by_const_ref(text, settings)) {
    return;
  }
  if (settings.enabled) {
    Banner banner{settings.title};
    show(banner);
  }
}

void copy_on_enabled_after_tree_load_bad(const Node& root) {
  Settings settings;
  if (!load_tree(root, settings)) {
    return;
  }
  if (settings.enabled) {
    Banner banner{settings.title};
    show(banner);
  }
}

void copy_on_enabled_after_forwarded_load_bad(const char* text) {
  Settings settings;
  if (!load_forwarded(text, settings)) {
    return;
  }
  if (settings.enabled) {
    Banner banner{settings.title};
    show(banner);
  }
}

struct Screen {
  std::string message;

  void assign_on_enabled_after_load_bad(const char* text) {
    Settings settings;
    if (!load_by_value(text, settings)) {
      return;
    }
    if (settings.enabled) {
      message = settings.body;
    }
  }
};

void npe_on_enabled_after_load_bad(const char* text) {
  Settings settings;
  if (!load_by_value(text, settings)) {
    return;
  }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

void npe_on_enabled_after_local_handle_bad(const char* text) {
  Settings settings;
  {
    Handle handle{&settings};
    read_by_const_ref(handle, text);
  }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

// The paths that do not depend on what was loaded report whatever the destructor does.
void copy_on_failed_load_bad(const char* text) {
  Settings settings;
  if (!load_by_value(text, settings)) {
    Banner banner{settings.title};
    show(banner);
  }
}

void copy_on_disabled_after_load_bad(const char* text) {
  Settings settings;
  if (!load_by_value(text, settings)) {
    return;
  }
  if (!settings.enabled) {
    Banner banner{settings.title};
    show(banner);
  }
}

// The whole source is used after the copy, so the copy is needed.
void copy_then_whole_source_used_after_load_ok(const char* text) {
  Settings settings;
  if (!load_by_value(text, settings)) {
    return;
  }
  if (settings.enabled) {
    Banner banner{settings.title};
    show(banner);
    log_settings(settings);
  }
}

// No call could write through the handle.
void unused_handle_keeps_contents_ok() {
  Settings settings;
  { Handle handle{&settings}; }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

// Only the object lent to the call is affected.
void handle_over_other_object_keeps_contents_ok(const char* text) {
  Settings loaded;
  Settings other;
  {
    Handle handle{&loaded};
    read_by_const_ref(handle, text);
  }
  { Handle handle{&other}; }
  if (other.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

// The effect is applied once: a later handle does not undo what this procedure wrote since.
void second_handle_keeps_later_write_ok(const char* text) {
  Settings settings;
  {
    Handle handle{&settings};
    read_by_const_ref(handle, text);
  }
  settings.enabled = false;
  { Handle handle{&settings}; }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

// Typed and const handles say what the callee may do with the object: nothing is written.
struct ConstView {
  const Settings* settings;
  ~ConstView() noexcept = default;
};

struct ConstHandle {
  const void* object;
  ~ConstHandle() noexcept = default;
};

bool read_const_view(ConstView view, const char* text);
bool read_const_handle(ConstHandle handle, const char* text);

void typed_const_view_keeps_contents_ok(const char* text) {
  Settings settings;
  if (!read_const_view(ConstView{&settings}, text)) {
    return;
  }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

void const_handle_keeps_contents_ok(const char* text) {
  Settings settings;
  {
    ConstHandle handle{&settings};
    read_const_handle(handle, text);
  }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

// Views destroyed with no call that could write through them change nothing.
struct Cell {
  int flag;
  int* pointer;
};

struct ReadOnlyView {
  const Cell* cell;
  ~ReadOnlyView() = default;
};

struct ErasedView {
  void* object;
  ~ErasedView() = default;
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

void allocation_behind_erased_view_leaks_bad(Cell& external) {
  external.pointer = new int(42);
  { ErasedView view{&external}; }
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

// Limitations. A handle with an implicit destructor is never destroyed by a call, so the write is
// never applied.
struct PlainHandle {
  void* object;
};

bool read_plain(PlainHandle handle, const char* text);

void FN_copy_on_enabled_after_plain_load_bad(const char* text) {
  Settings settings;
  PlainHandle handle{&settings};
  if (!read_plain(handle, text)) {
    return;
  }
  if (settings.enabled) {
    Banner banner{settings.title};
    show(banner);
  }
}

// The write is applied when the handle dies: what is read before then is the old contents, and
// what this procedure stores before then is forgotten.
bool load_and_check(const char* text, Settings& out) {
  Handle handle{&out};
  if (!read_by_const_ref(handle, text)) {
    return false;
  }
  return out.enabled;
}

void FN_npe_on_flag_read_inside_handle_scope_bad(const char* text) {
  Settings settings;
  if (load_and_check(text, settings)) {
    int* p = nullptr;
    *p = 1;
  }
}

void FN_null_stored_while_handle_alive_bad(const char* text) {
  Cell cell{0, nullptr};
  {
    Handle handle{&cell};
    read_by_const_ref(handle, text);
    cell.pointer = nullptr;
  }
  *cell.pointer = 1;
}

// A typed handle to a non-const object is not covered.
struct MutableView {
  Settings* settings;
  ~MutableView() noexcept = default;
};

bool read_mutable_view(MutableView view, const char* text);

void FN_npe_on_enabled_after_typed_view_load_bad(const char* text) {
  Settings settings;
  {
    MutableView view{&settings};
    read_mutable_view(view, text);
  }
  if (settings.enabled) {
    int* p = nullptr;
    *p = 1;
  }
}

void unchanged_true_positive_bad() {
  int* p = nullptr;
  *p = 1;
}

} // namespace trivial_destructor_erased_handle
