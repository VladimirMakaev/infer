/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <string.h>
#include <unistd.h>

// A loop over a local table of known entries, ending at a sentinel entry, is cut before it
// reaches the sentinel: past the iteration bound the loop head keeps its previous states (here,
// with six entries), and a loop head that already holds as many states as the disjunct limit on
// entry rejects every state coming back along the back edge. The table bounds the loop, so the
// analysis continues past it from a discarded state and the leak after the loop is reported.
// global_constants.c and latent.c have siblings of the iteration-bound cut.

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

// Guards over a formal, a local assigned from it and the result of a call without a body are
// decided exactly by the arithmetic, so the analysis continues past the loop.
void leak_after_exact_guards_bad(int mode) {
  if (mode != 2) {
    return;
  }
  int copy = mode;
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (copy == 2 && table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}

// The analysis continues past such a loop only if every guard of the procedure, before the loop
// as well as after it, tests values that its arithmetic represents exactly. A guard over anything
// else may hold in the abstraction and not in the program, and none of the procedures below is
// continued. Arithmetic first: a square is 0 or 1 modulo 4, and a left shift clears the low bit.

void null_after_square_modulo_ok(unsigned int x) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if ((x * x) % 4 == 2) {
    int* p = 0;
    *p = 1;
  }
}

void null_after_odd_shift_ok(unsigned int x) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if ((x << 1) & 1) {
    int* p = 0;
    *p = 1;
  }
}

void no_leak_after_odd_shift_ok(unsigned int x) {
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if ((x << 1) & 1) {
    return;
  }
  close(fd);
}

// the same guard on a value computed before the loop
void null_after_stored_odd_shift_ok(unsigned int x) {
  unsigned int odd = (x << 1) & 1;
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (odd) {
    int* p = 0;
    *p = 1;
  }
}

// an impossible guard before the loop: the loop is entered only on an infeasible path
void null_after_unreachable_entry_ok(unsigned int x) {
  if (((x << 1) & 1) == 0) {
    return;
  }
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  int* p = 0;
  *p = 1;
}

// the same guard before and after the loop
void null_after_repeated_guard_ok(unsigned int x) {
  unsigned int odd = (x << 1) & 1;
  if (odd == 0) {
    return;
  }
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (odd) {
    int* p = 0;
    *p = 1;
  }
}

// an alias of a local, and of a field of a local
void null_after_alias_ok(unsigned int x) {
  unsigned int odd = (x << 1) & 1;
  unsigned int* alias = &odd;
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (*alias) {
    int* p = 0;
    *p = 1;
  }
}

struct table_loop_flags {
  unsigned int odd;
};

void null_after_field_alias_ok(unsigned int x) {
  struct table_loop_flags flags;
  flags.odd = (x << 1) & 1;
  unsigned int* alias = &flags.odd;
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (*alias) {
    int* p = 0;
    *p = 1;
  }
}

void no_leak_after_alias_ok(unsigned int x) {
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  unsigned int odd = (x << 1) & 1;
  unsigned int* alias = &odd;
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (*alias) {
    return;
  }
  close(fd);
}

// a captured callee that writes a global, one that returns the value, and a copy through memory
static unsigned int table_loop_global_odd;

static void table_loop_set_odd(unsigned int x) { table_loop_global_odd = (x << 1) & 1; }

static unsigned int table_loop_odd(unsigned int x) { return (x << 1) & 1; }

void null_after_callee_global_ok(unsigned int x) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  table_loop_set_odd(x);
  if (table_loop_global_odd) {
    int* p = 0;
    *p = 1;
  }
}

void null_after_callee_result_ok(unsigned int x) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if (table_loop_odd(x)) {
    int* p = 0;
    *p = 1;
  }
}

void null_after_memcpy_ok(unsigned int x) {
  unsigned int odd = (x << 1) & 1;
  unsigned int copy = 0;
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  memcpy(&copy, &odd, sizeof(odd));
  if (copy) {
    int* p = 0;
    *p = 1;
  }
}

// finite widths: a byte is never 256, and a 32-bit unsigned sum wraps around
void null_after_narrowing_ok(unsigned int x) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  unsigned char byte = (unsigned char)x;
  if (byte == 256) {
    int* p = 0;
    *p = 1;
  }
}

void null_after_wraparound_ok(unsigned int x) {
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  unsigned int y = x + 1U;
  if ((unsigned long long)y == 4294967296ULL) {
    int* p = 0;
    *p = 1;
  }
}

// Limitation: a guard over a shift is not continued even where the state decides it (3 << 1 is
// even).
void FN_leak_after_decided_shift_bad(void) {
  unsigned int three = 3;
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct table_loop_entry table[] = {
      {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {1, -1}, {0, -1}};
  for (int i = 0; table[i].enabled; i++) {
    table[i].fd = table_loop_acquire(i);
  }
  if ((three << 1) & 1) {
    close(fd);
    return;
  }
  if (table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}

// A volatile table can change between two reads with no store in the code, so it bounds nothing
// and the analysis does not continue past the loop.
void FN_leak_after_volatile_table_bad(void) {
  volatile int enabled[] = {1, 1, 1, 1, 1, 1, 0};
  int fd = open("table_loop", O_RDONLY);
  if (fd < 0) {
    return;
  }
  for (int i = 0; enabled[i]; i++) {
    (void)table_loop_acquire(i);
  }
  if (table_loop_unknown()) {
    return; // leaks fd
  }
  close(fd);
}
