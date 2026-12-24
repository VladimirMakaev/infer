/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <stdlib.h>
#include <unistd.h>

struct interior_view {
  int id;
};

struct interior_box {
  struct interior_view view;
  int fd;
};

struct interior_holder {
  struct interior_view* view;
};

// The caller keeps the returned pointer to the first member, which is the
// address of the whole box, so the sibling fd stays reachable and can be closed
// through it later. FP: PULSE_RESOURCE_LEAK on the fd at the return, as only
// the member is kept reachable.
struct interior_view* FP_interior_open_view_ok(const char* path) {
  struct interior_box* box = malloc(sizeof(struct interior_box));
  if (box == NULL) {
    return NULL;
  }
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    free(box);
    return NULL;
  }
  box->view.id = 0;
  box->fd = fd;
  return &box->view;
}

void interior_keep_view_ok(struct interior_holder* holder, const char* path) {
  holder->view = FP_interior_open_view_ok(path);
}

struct interior_box* interior_open_box(const char* path) {
  struct interior_box* box = malloc(sizeof(struct interior_box));
  if (box == NULL) {
    return NULL;
  }
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    free(box);
    return NULL;
  }
  box->view.id = 0;
  box->fd = fd;
  return box;
}

struct interior_box* interior_return_box_ok(const char* path) {
  return interior_open_box(path);
}

void interior_close_box_ok(const char* path) {
  struct interior_box* box = interior_open_box(path);
  if (box != NULL) {
    close(box->fd);
    free(box);
  }
}

void interior_drop_box_bad(const char* path) { interior_open_box(path); }

void interior_free_box_without_close_bad(const char* path) {
  struct interior_box* box = interior_open_box(path);
  if (box != NULL) {
    free(box);
  }
}
