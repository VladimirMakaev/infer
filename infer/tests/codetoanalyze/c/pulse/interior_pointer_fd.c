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
// through it later.
struct interior_view* interior_open_view_ok(const char* path) {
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
  holder->view = interior_open_view_ok(path);
}

// nothing keeps the view: the fd opened by the callee leaks here
void interior_drop_view_bad(const char* path) { interior_open_view_ok(path); }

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

// The box holds the caller's fd and only a view of it is returned: the callers
// that keep the view keep the fd. As for make_view in memory_leak.c, the box
// itself is reported here, where only the view is left of it: a leak for the
// callers that drop the view, a false positive for the others.
struct interior_view* interior_attach_fd(int fd) {
  struct interior_box* box = malloc(sizeof(struct interior_box));
  if (box == NULL) {
    return NULL;
  }
  box->view.id = 1;
  box->fd = fd;
  return &box->view;
}

void interior_keep_attached_view_ok(struct interior_holder* holder,
                                    const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct interior_view* view = interior_attach_fd(fd);
  if (view == NULL) {
    close(fd);
    return;
  }
  holder->view = view;
}

// the wrapper sees the box, but not its allocation
struct interior_view* interior_attach_fd_wrapper(int fd) {
  return interior_attach_fd(fd);
}

void interior_keep_wrapped_view_ok(struct interior_holder* holder,
                                   const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct interior_view* view = interior_attach_fd_wrapper(fd);
  if (view == NULL) {
    close(fd);
    return;
  }
  holder->view = view;
}

void interior_drop_attached_view_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  if (interior_attach_fd(fd) == NULL) {
    close(fd);
  }
}

// only a value read through the view is kept
int interior_read_attached_view_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return -1;
  }
  struct interior_view* view = interior_attach_fd(fd);
  if (view == NULL) {
    close(fd);
    return -1;
  }
  return view->id;
}

// the callee stores the view in the caller's holder; the box is reported here
// as in interior_attach_fd
void interior_register_fd(struct interior_holder* holder, int fd) {
  struct interior_box* box = malloc(sizeof(struct interior_box));
  if (box == NULL) {
    close(fd);
    return;
  }
  box->fd = fd;
  holder->view = &box->view;
}

void interior_register_opened_fd_ok(struct interior_holder* holder,
                                    const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd >= 0) {
    interior_register_fd(holder, fd);
  }
}

struct interior_tail_box {
  int fd;
  struct interior_view view;
};

// the view is at a nonzero offset of the box
struct interior_view* interior_attach_fd_tail_ok(int fd) {
  struct interior_tail_box* box = malloc(sizeof(struct interior_tail_box));
  if (box == NULL) {
    return NULL;
  }
  box->view.id = 2;
  box->fd = fd;
  return &box->view;
}

void interior_keep_tail_view_ok(struct interior_holder* holder,
                                const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct interior_view* view = interior_attach_fd_tail_ok(fd);
  if (view == NULL) {
    close(fd);
    return;
  }
  holder->view = view;
}

struct interior_buffer_box {
  struct interior_view view;
  char* buffer;
};

// the box holds memory instead of a fd
struct interior_view* interior_attach_buffer_ok(void) {
  struct interior_buffer_box* box = malloc(sizeof(struct interior_buffer_box));
  if (box == NULL) {
    return NULL;
  }
  box->buffer = malloc(16);
  return &box->view;
}

void interior_keep_buffer_view_ok(struct interior_holder* holder) {
  holder->view = interior_attach_buffer_ok();
}

void interior_drop_buffer_view_bad(void) { interior_attach_buffer_ok(); }

// The box is a local, whose storage ends with the function: the buffer leaks
// although the holder keeps a view of the box.
void interior_local_box_buffer_bad(struct interior_holder* holder) {
  struct interior_buffer_box box;
  box.buffer = malloc(16);
  holder->view = &box.view;
}

// The box is freed without closing its fd: the fd leaks although the caller
// gets a view of the box.
struct interior_view* interior_free_box_return_view_bad(const char* path) {
  struct interior_box* box = malloc(sizeof(struct interior_box));
  if (box == NULL) {
    return NULL;
  }
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    free(box);
    return NULL;
  }
  struct interior_view* view = &box->view;
  box->fd = fd;
  free(box);
  return view;
}
