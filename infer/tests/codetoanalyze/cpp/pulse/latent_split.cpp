/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A null that only depends on a library or a symbol being missing, reached
// through an object that opens its library once. Each path is split on the
// object's state on entry (already opened or not); one half alone looks like it
// depends on that state, both halves together do not.

// may return null: the tests run with --pulse-model-return-nullable dangerous
void* dangerous_open_library(const char* name);
void* dangerous_find_symbol(void* library, const char* symbol);

namespace latent_split {

struct Widget {
  int x;
};

class Library {
 public:
  explicit Library(const char* name) : name_(name), handle_(nullptr) {}

  void* open() {
    if (handle_ == nullptr) {
      handle_ = dangerous_open_library(name_);
    }
    return handle_;
  }

  bool is_open() const { return handle_ != nullptr; }

 private:
  const char* name_;
  void* handle_;
};

Library g_library("libwidget.so");

Widget g_widget;

bool has_widget_symbol(Library& library) {
  void* handle = library.open();
  return handle != nullptr &&
         dangerous_find_symbol(handle, "make_widget") != nullptr;
}

Widget* make_widget(Library& library) {
  if (has_widget_symbol(library)) {
    return &g_widget;
  }
  return nullptr;
}

void global_library_widget_bad() {
  Widget* widget = make_widget(g_library);
  widget->x = 1;
}

// the object's state is the caller's, but the null happens in every state
void param_library_widget_bad(Library& library) {
  Widget* widget = make_widget(library);
  widget->x = 1;
}

// control: a local object's state is known
void local_library_widget_bad() {
  Library library("libwidget.so");
  Widget* widget = make_widget(library);
  widget->x = 1;
}

void global_library_widget_checked_ok() {
  Widget* widget = make_widget(g_library);
  if (widget != nullptr) {
    widget->x = 1;
  }
}

// null only when the library is not open yet: one half only, stays latent
Widget* widget_if_open(Library& library) {
  if (library.is_open()) {
    return &g_widget;
  }
  return nullptr;
}

void one_sided_split_ok() { widget_if_open(g_library)->x = 1; }

struct Pair {
  void* first;
  void* second;
};

Pair g_pair;

// null when [first] is null, or when both are set: the second half also tests
// another cell, so the halves do not cover every state
Widget* widget_from_pair(Pair& pair) {
  if (pair.first == nullptr) {
    return nullptr;
  }
  if (pair.second != nullptr) {
    return nullptr;
  }
  return &g_widget;
}

void split_with_another_cell_ok() { widget_from_pair(g_pair)->x = 1; }

struct Counter {
  int count;
};

Counter g_counter;

Widget* widget_for_count(Counter& counter) {
  if (counter.count > 5) {
    return nullptr;
  }
  return static_cast<Widget*>(dangerous_find_symbol(nullptr, "widget"));
}

// only a split on a cell being null or not is recognized, not on a comparison
void FN_split_on_comparison_bad() { widget_for_count(g_counter)->x = 1; }

struct Cell {
  int key;
  int* on_zero;
  int* on_nonzero;
};

Widget g_safe_widget;

// each null return first dereferences its own guard, a condition the split
// keeps, so the halves do not pair; the only caller takes the safe return
static Widget* choose_widget(Cell& cell) {
  int* guard = cell.key == 0 ? cell.on_zero : cell.on_nonzero;
  if (!guard) {
    return &g_safe_widget;
  }
  *guard = 1;
  return nullptr;
}

static void use_widget(Cell& cell) { choose_widget(cell)->x = 1; }

void null_guards_ok(int key) {
  Cell cell{key, nullptr, nullptr};
  use_widget(cell);
}

struct KeyBase {
  int key;
};

struct KeyDerived : KeyBase {
  int key;
};

bool coin();

// one half tests the base class's key, the other the derived class's key of
// the same name: two cells, so the halves do not cover every state
static Widget* widget_from_hidden_keys(KeyDerived& keys) {
  if (coin()) {
    if (static_cast<KeyBase&>(keys).key == 0) {
      return nullptr;
    }
  } else if (keys.key != 0) {
    return nullptr;
  }
  return &g_widget;
}

void hidden_key_split_ok(KeyDerived& keys) { widget_from_hidden_keys(keys)->x = 1; }

} // namespace latent_split
