/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <limits.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

// A loop whose exit test fails in its first iterations, such as a walk over a local table ended by
// a sentinel entry, or a loop with a constant bound, reaches the iteration bound before any state
// leaves it. When no state reaches any of its exits, once the procedure is analyzed, one of the
// states the bound kept out goes on through the loop, one iteration after the other, for a bounded
// number of extra iterations; the states it brings out of the loop are analyzed from there. Those
// paths are reported on but stay out of the procedure's summary.

struct table_loop_entry {
  int enabled;
  int fd;
};

int table_loop_acquire(int index);
int table_loop_unknown(void);

void leak_after_two_entry_table_bad(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}, {0, -1}};
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}

void leak_after_six_entry_table_bad(void) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}

void leak_after_thirteen_entry_table_bad(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1},
                                     {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1},
                                     {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}

void leak_after_symbolic_bound_loop_bad(int n) {
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  for (int i = 0; i < n; i++) {
    (void)table_loop_acquire(i);
  }
  if (table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}

void no_leak_after_six_entry_table_ok(void) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  close(fd);
}

// tables of string literals and of addresses of globals

struct named_entry {
  const char* name;
  int value;
};

int null_after_3_literal_rows_bad(void) {
  struct named_entry table[] = {{"a", -1}, {"b", -1}, {"c", -1}, {NULL, -1}};
  for (int i = 0; table[i].name; i++) {
    table[i].value = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_4_literal_rows_bad(void) {
  struct named_entry table[] = {
      {"a", -1}, {"b", -1}, {"c", -1}, {"d", -1}, {NULL, -1}};
  for (int i = 0; table[i].name; i++) {
    table[i].value = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_6_literal_rows_bad(void) {
  struct named_entry table[] = {{"a", -1}, {"b", -1}, {"c", -1}, {"d", -1},
                                {"e", -1}, {"f", -1}, {NULL, -1}};
  for (int i = 0; table[i].name; i++) {
    table[i].value = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int leak_after_4_literal_rows_bad(void) {
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return 0;
  }
  struct named_entry table[] = {
      {"a", -1}, {"b", -1}, {"c", -1}, {"d", -1}, {NULL, -1}};
  for (int i = 0; table[i].name; i++) {
    table[i].value = table_loop_acquire(i);
  }
  if (table_loop_unknown()) {
    return 1; // leaks fd
  }
  close(fd);
  return 0;
}

int table_loop_g0, table_loop_g1, table_loop_g2, table_loop_g3;

struct global_entry {
  int* global;
  int value;
};

int null_after_3_global_address_rows_bad(void) {
  struct global_entry table[] = {
      {&table_loop_g0, -1}, {&table_loop_g1, -1}, {&table_loop_g2, -1}, {NULL, -1}};
  for (int i = 0; table[i].global; i++) {
    table[i].value = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_4_global_address_rows_bad(void) {
  struct global_entry table[] = {{&table_loop_g0, -1},
                                 {&table_loop_g1, -1},
                                 {&table_loop_g2, -1},
                                 {&table_loop_g3, -1},
                                 {NULL, -1}};
  for (int i = 0; table[i].global; i++) {
    table[i].value = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

// loops with a constant bound

int null_after_constant_bound_loop_bad(void) {
  for (int i = 0; i < 10; i++) {
    table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_decreasing_loop_bad(void) {
  for (int i = 10; i > 0; i--) {
    table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_two_constant_bound_loops_bad(void) {
  for (int i = 0; i < 10; i += 2) {
    table_loop_acquire(i);
  }
  for (int j = 0; j < 10; j++) {
    table_loop_acquire(j);
  }
  int* p = NULL;
  return *p;
}

int null_after_break_from_table_walk_bad(void) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  int i = 0;
  for (;;) {
    if (!table[i].enabled) {
      break;
    }
    table[i].fd = table_loop_acquire(i);
    i++;
  }
  int* p = NULL;
  return *p;
}

// the counter takes its exact values: the loop leaves with i == 20 and j == i
int counter_after_loop_bad(void) {
  int i = 0;
  for (; i < 20; ++i) {
    table_loop_acquire(i);
  }
  if (i == 20) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int counter_past_exit_value_ok(void) {
  int i = 0;
  for (; i < 20; ++i) {
    table_loop_acquire(i);
  }
  if (i > 20) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int counters_in_lockstep_ok(void) {
  int i = 0, j = 0;
  for (; i < 20; ++i, ++j) {
    table_loop_acquire(i);
  }
  if (i != j) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int counter_after_table_walk_ok(void) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  int i = 0;
  while (table[i].enabled) {
    table[i].fd = table_loop_acquire(i);
    i++;
  }
  if (i < 4) {
    int* p = NULL;
    return *p;
  }
  return i;
}

// writes of the extra iterations are kept

struct table_loop_holder {
  int* ptr;
};

int table_loop_initialized = 42;

int* table_loop_global_ptr;

int read_after_last_iteration_write_ok(void) {
  struct table_loop_holder holder = {NULL};
  for (int i = 0; i < 20; ++i) {
    if (i == 19) {
      holder.ptr = &table_loop_initialized;
    }
  }
  return *holder.ptr;
}

int read_after_last_iteration_global_write_ok(void) {
  table_loop_global_ptr = NULL;
  for (int i = 0; i < 20; ++i) {
    if (i == 19) {
      table_loop_global_ptr = &table_loop_initialized;
    }
  }
  return *table_loop_global_ptr;
}

int read_after_initialization_loop_ok(void) {
  int a[8];
  for (int i = 0; i < 8; i++) {
    a[i] = i;
  }
  return a[7];
}

int read_after_heap_initialization_loop_ok(void) {
  int* a = malloc(8 * sizeof(int));
  if (a == NULL) {
    return 0;
  }
  for (int i = 0; i < 8; i++) {
    a[i] = i;
  }
  int r = a[7];
  free(a);
  return r;
}

int read_after_conditional_write_loop_ok(void) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  int last;
  for (int i = 0; table[i].enabled; i++) {
    last = i;
  }
  return last;
}

// the other exits of the extra iterations are taken

int not_found_after_lookup_of_absent_key_bad(void) {
  struct table_loop_entry table[] = {{1, 1}, {1, 2}, {1, 3}, {1, 4}, {1, 5}, {0, 0}};
  for (int i = 0; table[i].enabled; i++) {
    if (table[i].fd == 42) {
      return i;
    }
  }
  int* p = NULL;
  return *p;
}

int not_found_after_lookup_of_present_key_ok(void) {
  struct table_loop_entry table[] = {{1, 1}, {1, 2}, {1, 3}, {1, 4}, {1, 5}, {0, 0}};
  for (int i = 0; table[i].enabled; i++) {
    if (table[i].fd == 5) {
      return i;
    }
  }
  int* p = NULL;
  return *p;
}

int counter_after_break_ok(void) {
  int i = 0;
  for (; i < 20; ++i) {
    table_loop_acquire(i);
    if (i == 10) {
      break;
    }
  }
  if (i == 20) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// loops that do not exit within the extra iterations stay without an exit

int null_after_nonterminating_loop_ok(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled;) {
    table[i].fd = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_masked_cyclic_loop_ok(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}};
  for (int i = 0; table[i & 1].enabled; i++) {
    table[i & 1].fd = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_modulo_cyclic_loop_ok(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}};
  for (int i = 0; table[i % 5].enabled; i++) {
    table[i % 5].fd = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_bounded_cyclic_counter_ok(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}};
  for (int i = 0; table[i].enabled; i = (i + 1) % 5) {
    table[i].fd = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_constant_reset_loop_ok(void) {
  struct table_loop_entry table[] = {{1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}};
  for (int i = 0; table[i].enabled; i++) {
    if (i == 4) {
      i = -1;
    }
    table[i + 1].fd = table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_skipping_stride_ok(void) {
  for (int i = 0; i != 21; i += 2) {
    table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int null_after_stalling_loop_ok(void) {
  int i = 0;
  while (i < 20) {
    table_loop_acquire(i);
    if (i < 10) {
      ++i;
    }
  }
  int* p = NULL;
  return *p;
}

// Loops that are not recovered, and keep no exit as without the extra iterations. Pulse's integers
// do not wrap around, so a loop computing a value of an unsigned kind or of one narrower than int
// could exit, or leave values, where the program cannot. Some models give values less precise than
// the program's, so a loop using the result of a modelled call, or holding memory from an
// allocation model, could too.

int unsigned_counter_cannot_exit_ok(void) {
  for (unsigned i = UINT_MAX - 15; i <= UINT_MAX; ++i) {
    table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int narrow_counter_wraps_around_ok(void) {
  unsigned char value = 240;
  for (int i = 0; i < 20; ++i) {
    ++value;
  }
  if (value != 4) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int modelled_result_in_loop_ok(void) {
  int differ = 0;
  for (int i = 0; i < 20; ++i) {
    if (i == 12) {
      differ = memcmp("a", "a", 1);
    }
  }
  if (differ) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int allocated_contents_after_loop_ok(void) {
  int* zeroed = calloc(1, sizeof(int));
  if (zeroed == NULL) {
    return 0;
  }
  for (int i = 0; i < 20; ++i) {
    table_loop_acquire(i);
  }
  int r = 0;
  if (*zeroed != 0) {
    int* p = NULL;
    r = *p;
  }
  free(zeroed);
  return r;
}

int FN_null_after_unsigned_counter_loop_bad(void) {
  for (unsigned i = 0; i < 20; ++i) {
    table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int FN_null_after_narrow_counter_loop_bad(void) {
  for (short i = 0; i < 20; ++i) {
    table_loop_acquire(i);
  }
  int* p = NULL;
  return *p;
}

int FN_null_after_loop_using_modelled_result_bad(const char* name) {
  int total = 0;
  for (int i = 0; i < 20; ++i) {
    total += (int)strlen(name);
  }
  int* p = NULL;
  return *p + total;
}

int FN_null_after_loop_holding_allocated_memory_bad(void) {
  int* buffer = malloc(sizeof(int));
  if (buffer == NULL) {
    return 0;
  }
  for (int i = 0; i < 20; ++i) {
    table_loop_acquire(i);
  }
  free(buffer);
  int* p = NULL;
  return *p;
}

// the extra paths stay out of the summary: callers see the same states as without them

int* table_loop_pick(int mode) {
  if (mode == 0) {
    for (int i = 0; i < 20; ++i) {
      table_loop_acquire(i);
    }
    return &table_loop_initialized;
  }
  return NULL;
}

int deref_picked_latent(int mode) { return *table_loop_pick(mode); }

int deref_picked_bad(void) { return deref_picked_latent(1); }

void table_loop_pick_fill(int mode, int* out) {
  if (mode == 0) {
    for (int i = 0; i < 20; ++i) {
      table_loop_acquire(i);
    }
    *out = 5;
  }
}

int read_picked_fill_bad(int mode) {
  int value;
  table_loop_pick_fill(mode, &value);
  return value;
}

// Known false negatives: the extra paths are not part of the summary, so a caller does not see them;
// a loop inside another loop gets no extra iterations unless the outer loop is itself run again by
// recovered paths; and a loop whose head holds as many states as the disjunct limit before the bound
// gets none, as here, where each test on the key doubles them.

int* null_after_constant_bound_loop(void) {
  for (int i = 0; i < 10; i++) {
    table_loop_acquire(i);
  }
  return NULL;
}

int FN_deref_null_returned_after_constant_bound_loop_bad(void) {
  return *null_after_constant_bound_loop();
}

int FN_null_after_nested_constant_bound_loops_bad(void) {
  for (int i = 0; i < 10; i++) {
    for (int j = 0; j < 10; j++) {
      table_loop_acquire(i + j);
    }
  }
  int* p = NULL;
  return *p;
}

int FN_null_after_loop_setting_a_flag_bad(int key) {
  struct table_loop_entry table[] = {
      {1, 1}, {1, 2}, {1, 3}, {1, 4}, {1, 5}, {0, 0}};
  int found = 0;
  for (int i = 0; table[i].enabled; i++) {
    if (table[i].fd == key) {
      found = 1;
    }
  }
  int* p = NULL;
  return found + *p;
}
