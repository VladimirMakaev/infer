/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern "C" int open(const char*, int, ...);
extern "C" int close(int);
extern "C" int strcmp(const char*, const char*);
extern void observe(const char*);

// Each table size has a distinct procedure; the 13-row case exercises both
// iteration and disjunct limits. No budget increase is part of this fixture.
int local_four_bad() {
  const char* rows[] = {"a", "b", "c", "d", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

int local_six_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

int local_thirteen_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", "g",
                        "h", "i", "j", "k", "l", "m", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

void local_six_resource_bad() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
}

void local_four_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  close(fd);
}

void local_six_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  close(fd);
}

void local_thirteen_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", "g",
                        "h", "i", "j", "k", "l", "m", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  close(fd);
}

int counted_four_bad() {
  for (unsigned i = 0; i < 4; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

int counted_thirteen_bad() {
  for (unsigned i = 0; i < 13; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

int counted_nested_bad() {
  for (unsigned outer = 0; outer < 4; ++outer)
    for (unsigned inner = 0; inner < 6; ++inner)
      observe("entry");
  int* missing = nullptr;
  return *missing;
}

void counted_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  for (unsigned i = 0; i < 6; ++i)
    observe("entry");
  close(fd);
}

const char* lookup_four(const char* key) {
  const char* rows[] = {"a", "b", "c", "d", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    if (strcmp(rows[i], key) == 0)
      return rows[i];
  return nullptr;
}

const char* lookup_thirteen(const char* key) {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", "g",
                        "h", "i", "j", "k", "l", "m", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    if (strcmp(rows[i], key) == 0)
      return rows[i];
  return nullptr;
}

int lookup_index_six(const char* key) {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    if (strcmp(rows[i], key) == 0)
      return static_cast<int>(i);
  return -1;
}

int caller_null_not_found_four_bad() {
  if (!lookup_four("absent")) {
    int* missing = nullptr;
    return *missing;
  }
  return 0;
}

int caller_null_not_found_thirteen_bad() {
  if (!lookup_thirteen("absent")) {
    int* missing = nullptr;
    return *missing;
  }
  return 0;
}

int caller_index_not_found_six_bad() {
  if (lookup_index_six("absent") == -1) {
    int* missing = nullptr;
    return *missing;
  }
  return 0;
}

int caller_null_not_found_ok() {
  const char* found = lookup_four("absent");
  if (!found)
    return 0;
  return *found;
}

int caller_index_not_found_ok() {
  int found = lookup_index_six("absent");
  if (found < 0)
    return 0;
  return found;
}

const char* global_rows[] = {"a", "b", "c", "d", "e", "f", nullptr};

int global_storage_bad() {
  for (unsigned i = 0; global_rows[i]; ++i)
    observe(global_rows[i]);
  int* missing = nullptr;
  return *missing;
}

void global_storage_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  for (unsigned i = 0; global_rows[i]; ++i)
    observe(global_rows[i]);
  close(fd);
}

int static_storage_bad() {
  static const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

void static_storage_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  static const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  close(fd);
}

int pointer_walk_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (const char** cursor = rows; *cursor; ++cursor)
    observe(*cursor);
  int* missing = nullptr;
  return *missing;
}

void pointer_walk_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (const char** cursor = rows; *cursor; ++cursor)
    observe(*cursor);
  close(fd);
}

int explicit_break_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i) {
    observe(rows[i]);
    break;
  }
  int* missing = nullptr;
  return *missing;
}

void explicit_break_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i) {
    observe(rows[i]);
    break;
  }
  close(fd);
}

int cyclic_mask_never_exits_ok() {
  const char* rows[] = {"a", "b"};
  for (unsigned i = 0; rows[i & 1]; ++i)
    observe(rows[i & 1]);
  int* missing = nullptr;
  return *missing;
}

int cyclic_modulo_never_exits_ok() {
  const char* rows[] = {"a", "b"};
  for (unsigned i = 0;; ++i) {
    int j = static_cast<int>(i % 2);
    if (j < 0 || j >= 2)
      continue;
    if (!rows[j])
      break;
    observe(rows[j]);
  }
  int* missing = nullptr;
  return *missing;
}

int cyclic_counter_never_exits_ok() {
  for (unsigned i = 0; i < 2; i = (i + 1) & 1)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

int constant_reset_never_exits_ok() {
  unsigned i = 0;
  while (i < 1) {
    observe("entry");
    i = 0;
  }
  int* missing = nullptr;
  return *missing;
}

int derived_overwritten_each_iteration_bad() {
  int derived = 0;
  for (unsigned i = 0; i < 6; ++i) {
    derived = static_cast<int>(i & 1);
    if (derived)
      observe("odd");
  }
  int* missing = nullptr;
  return *missing + derived;
}

// Preserve both not-found representations across a call boundary. The index
// lookup has no -1 outcome when its loop exit is lost; this wrapper then has
// no nullptr outcome, and the caller's error path disappears as well.
const char* lookup_null_via_index_six(const char* key) {
  if (lookup_index_six(key) < 0)
    return nullptr;
  return "present";
}

int caller_wrapped_null_not_found_six_bad() {
  if (!lookup_null_via_index_six("absent")) {
    int* missing = nullptr;
    return *missing;
  }
  return 0;
}
