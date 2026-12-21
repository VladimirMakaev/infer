/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Two pre paths of a callee that meet below an array index in the caller: an alias specialization
// cannot express such a path, so the pre/posts that read both are lost. When the same callee also
// has pre/posts that read one object through two field paths, the alias they need must still be
// requested, whichever kind of pre/post comes first in the summary.
//
// As in two_pre_paths.cpp, the flags tested come from calls with no body and are dropped from
// the summaries, so a null dereference of a returned null is manifest in a caller. A callee with
// three paths tests two different flags: two calls to the same function with no arguments return
// the same value.

namespace two_pre_paths_elems {

bool unknown_flag();
bool other_flag();

struct Cell {
  int v;
};

// Same slot read twice: arr[i] and arr[j] with i == j in the caller.
int* read_idx_or_null(const Cell* const* arr, int i, int j, int* p) {
  if (unknown_flag()) {
    *p = arr[i]->v + arr[j]->v;
    return nullptr;
  }
  return p;
}

// FN: the alias is below an array index, which a specialization cannot express.
void FN_same_slot_two_indices_bad(const Cell* const* arr, int i, int* p) {
  int* r = read_idx_or_null(arr, i, i, p);
  *r = 1;
}

void two_slots_bad(const Cell* const* arr, int i, int j, int* p) {
  int* r = read_idx_or_null(arr, i, j, p);
  *r = 1;
}

// Every pre/post reads both slots.
int* read_idx_always(const Cell* const* arr, int i, int j, int* p) {
  *p = arr[i]->v + arr[j]->v;
  if (unknown_flag()) {
    return nullptr;
  }
  return p;
}

// FN: the summary cannot be applied at all and the call is treated as unknown.
void FN_same_slot_all_paths_bad(const Cell* const* arr, int i, int* p) {
  int* r = read_idx_always(arr, i, i, p);
  *r = 1;
}

// One object stored in two elements of an aggregate member array.
struct Pair {
  const Cell* e[2];
};

int* read_elems_or_null(const Pair& s, int* p) {
  if (unknown_flag()) {
    *p = s.e[0]->v + s.e[1]->v;
    return nullptr;
  }
  return p;
}

// FN: as above, the alias is below an array index.
void FN_same_object_two_elems_bad(const Cell* c, int* p) {
  const Pair s{{c, c}};
  int* r = read_elems_or_null(s, p);
  *r = 1;
}

void two_objects_two_elems_bad(const Cell* c, const Cell* d, int* p) {
  const Pair s{{c, d}};
  int* r = read_elems_or_null(s, p);
  *r = 1;
}

// One pre/post reads two slots, one reads two cells and returns null, one reads nothing.
int* read_slots_then_cells_or_null(
    const Cell* const* arr, int i, int j, const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = arr[i]->v + arr[j]->v;
    return p;
  }
  if (other_flag()) {
    *p = a->v + b->v;
    return nullptr;
  }
  return p;
}

void same_slot_and_object_bad(const Cell* const* arr, int i, const Cell* c, int* p) {
  int* r = read_slots_then_cells_or_null(arr, i, i, c, c, p);
  *r = 1;
}

void two_slots_and_objects_bad(
    const Cell* const* arr, int i, int j, const Cell* c, const Cell* d, int* p) {
  int* r = read_slots_then_cells_or_null(arr, i, j, c, d, p);
  *r = 1;
}

// The same pre/posts, written in the other order.
int* read_cells_then_slots_or_null(
    const Cell* const* arr, int i, int j, const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = a->v + b->v;
    return nullptr;
  }
  if (other_flag()) {
    *p = arr[i]->v + arr[j]->v;
    return p;
  }
  return p;
}

void same_object_and_slot_bad(const Cell* const* arr, int i, const Cell* c, int* p) {
  int* r = read_cells_then_slots_or_null(arr, i, i, c, c, p);
  *r = 1;
}

// Every pre/post reads two slots or two cells, so none applies without the alias.
int* read_slots_or_cells_always(
    const Cell* const* arr, int i, int j, const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = arr[i]->v + arr[j]->v;
    return p;
  }
  *p = a->v + b->v;
  if (other_flag()) {
    return nullptr;
  }
  return p;
}

void same_slot_and_object_all_paths_bad(const Cell* const* arr, int i, const Cell* c, int* p) {
  int* r = read_slots_or_cells_always(arr, i, i, c, c, p);
  *r = 1;
}

void two_slots_and_objects_all_paths_bad(
    const Cell* const* arr, int i, int j, const Cell* c, const Cell* d, int* p) {
  int* r = read_slots_or_cells_always(arr, i, j, c, d, p);
  *r = 1;
}

// The same, written in the other order.
int* read_cells_or_slots_always(
    const Cell* const* arr, int i, int j, const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = a->v + b->v;
    return nullptr;
  }
  *p = arr[i]->v + arr[j]->v;
  return p;
}

void same_object_and_slot_all_paths_bad(const Cell* const* arr, int i, const Cell* c, int* p) {
  int* r = read_cells_or_slots_always(arr, i, i, c, c, p);
  *r = 1;
}

// No null return on any path: the specialized summary must not invent one.
int* read_slots_then_cells_nonnull(
    const Cell* const* arr, int i, int j, const Cell* a, const Cell* b, int* p) {
  if (unknown_flag()) {
    *p = arr[i]->v + arr[j]->v;
    return p;
  }
  if (other_flag()) {
    *p = a->v + b->v;
  }
  return p;
}

void same_slot_and_object_ok(const Cell* const* arr, int i, const Cell* c, int* p) {
  int* r = read_slots_then_cells_nonnull(arr, i, i, c, c, p);
  *r = 1;
}

} // namespace two_pre_paths_elems
