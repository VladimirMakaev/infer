/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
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
