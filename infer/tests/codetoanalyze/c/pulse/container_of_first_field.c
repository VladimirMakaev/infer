/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <stddef.h>
#include <stdlib.h>
#include <unistd.h>

// The first field of a struct is at offset 0: a pointer to it is a pointer to
// the whole struct, and casting it back gives the struct (container_of at
// offset 0).

struct first_field_header {
  int kind;
  int flags;
};

// the first field is a struct
struct first_field_box {
  struct first_field_header header;
  int fd;
};

// the first field is the descriptor itself
struct first_field_fd {
  int fd;
  char* name;
};

// the header is not the first field
struct first_field_tail {
  int fd;
  struct first_field_header header;
};

struct first_field_header* first_field_attach(int fd) {
  struct first_field_box* box = calloc(1, sizeof(struct first_field_box));
  if (box == NULL) {
    return NULL;
  }
  box->header.kind = 1;
  box->fd = fd;
  return &box->header;
}

void first_field_destroy(struct first_field_header* header) {
  struct first_field_box* box = (struct first_field_box*)header;
  if (box->fd >= 0) {
    close(box->fd);
  }
  free(box);
}

void first_field_free_only(struct first_field_header* header) {
  free((struct first_field_box*)header);
}

// released through the cast back, in a callee
void first_field_attach_destroy_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach(fd);
  if (header == NULL) {
    close(fd);
    return;
  }
  header->flags = 1;
  first_field_destroy(header);
}

// released through the cast back, in the same procedure
void first_field_attach_close_inline_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach(fd);
  if (header == NULL) {
    close(fd);
    return;
  }
  struct first_field_box* box = (struct first_field_box*)header;
  close(box->fd);
  free(box);
}

// the view keeps the box, and so the descriptor, reachable
struct first_field_header* first_field_global_header;

void first_field_attach_keep_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach(fd);
  if (header == NULL) {
    close(fd);
    return;
  }
  first_field_global_header = header;
}

void first_field_attach_drop_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach(fd);
  if (header == NULL) {
    close(fd);
  }
}

// the box is freed through the view, the descriptor it holds is not closed
void first_field_attach_free_without_close_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach(fd);
  if (header == NULL) {
    close(fd);
    return;
  }
  first_field_free_only(header);
}

int* first_field_open_fd(const char* path) {
  struct first_field_fd* box = malloc(sizeof(struct first_field_fd));
  if (box == NULL) {
    return NULL;
  }
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    free(box);
    return NULL;
  }
  box->fd = fd;
  box->name = NULL;
  return &box->fd;
}

void first_field_close_fd(int* view) {
  struct first_field_fd* box = (struct first_field_fd*)view;
  close(box->fd);
  free(box->name);
  free(box);
}

void first_field_open_close_fd_ok(const char* path) {
  int* view = first_field_open_fd(path);
  if (view != NULL) {
    first_field_close_fd(view);
  }
}

void first_field_open_drop_fd_bad(const char* path) {
  first_field_open_fd(path);
}

void first_field_open_free_fd_bad(const char* path) {
  int* view = first_field_open_fd(path);
  if (view != NULL) {
    free((struct first_field_fd*)view);
  }
}

struct first_field_header* first_field_attach_tail(int fd) {
  struct first_field_tail* box = calloc(1, sizeof(struct first_field_tail));
  if (box == NULL) {
    return NULL;
  }
  box->header.kind = 2;
  box->fd = fd;
  return &box->header;
}

void first_field_destroy_tail(struct first_field_header* header) {
  struct first_field_tail* box =
      (struct first_field_tail*)((char*)header -
                                 offsetof(struct first_field_tail, header));
  close(box->fd);
  free(box);
}

// FP: the header is at a nonzero offset, and Pulse does not know the offsets
// of fields: the box is not found from the header, and the descriptor is
// reported as leaked
void FP_first_field_attach_tail_destroy_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach_tail(fd);
  if (header == NULL) {
    close(fd);
    return;
  }
  first_field_destroy_tail(header);
}

// a leading unnamed bit-field puts the header at a nonzero offset: freeing
// the header does not free the box
struct first_field_after_bits {
  unsigned int : 32;
  struct first_field_header header;
  int fd;
};

void first_field_after_bits_free_header_bad(void) {
  struct first_field_after_bits* box =
      malloc(sizeof(struct first_field_after_bits));
  if (box == NULL) {
    return;
  }
  box->header.kind = 1;
  free(&box->header);
}

void first_field_free_header_ok(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  box->header.kind = 1;
  free(&box->header);
}

// freeing the header frees the box, and the other way round
void first_field_use_box_after_free_header_bad(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  free(&box->header);
  box->fd = 42;
}

void first_field_free_header_then_box_bad(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  free(&box->header);
  free(box);
}

void first_field_use_header_after_free_box_bad(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  struct first_field_header* header = &box->header;
  free(box);
  header->kind = 42;
}

void first_field_release(struct first_field_header* header) { free(header); }

void first_field_use_box_after_release_bad(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  first_field_release(&box->header);
  box->fd = 42;
}

// only the descriptor is written: the header is never accessed in the callee
struct first_field_header* first_field_attach_untouched(int fd) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return NULL;
  }
  box->fd = fd;
  return &box->header;
}

void first_field_untouched_destroy_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach_untouched(fd);
  if (header != NULL) {
    first_field_destroy(header);
  } else {
    close(fd);
  }
}

void first_field_untouched_close_inline_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) {
    return;
  }
  struct first_field_header* header = first_field_attach_untouched(fd);
  if (header != NULL) {
    close(((struct first_field_box*)header)->fd);
    free(header);
  } else {
    close(fd);
  }
}

// handed to a function without a body, which may release the box
void first_field_consume(struct first_field_header* header);

struct first_field_header* first_field_make(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return NULL;
  }
  box->header.kind = 1;
  box->fd = -1;
  return &box->header;
}

void first_field_make_consume_ok(void) {
  struct first_field_header* header = first_field_make();
  if (header != NULL) {
    first_field_consume(header);
  }
}

void first_field_make_consume_again_ok(void) {
  first_field_consume(first_field_make());
}

void first_field_consume_box_ok(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box != NULL) {
    first_field_consume((struct first_field_header*)box);
  }
}

void first_field_consume_header_ok(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box != NULL) {
    box->fd = -1;
    first_field_consume(&box->header);
  }
}

void first_field_make_free_ok(void) { free(first_field_make()); }

void first_field_make_drop_bad(void) { first_field_make(); }

// the same box through both parameters, or two boxes
void first_field_write_if_same(struct first_field_header* header,
                               struct first_field_box* box,
                               int* dst) {
  if (((struct first_field_box*)header)->fd == box->fd) {
    *dst = 7;
  }
}

void first_field_same_box_two_parameters_bad(void) {
  struct first_field_box box;
  box.header.kind = 5;
  box.fd = 1;
  first_field_write_if_same(&box.header, &box, NULL);
}

void first_field_write_if_different(struct first_field_header* header,
                                    struct first_field_box* box,
                                    int* dst) {
  if (((struct first_field_box*)header)->fd != box->fd) {
    *dst = 7;
  }
}

void first_field_two_boxes_two_parameters_bad(void) {
  struct first_field_box box1, box2;
  box1.header.kind = 5;
  box1.fd = 1;
  box2.header.kind = 6;
  box2.fd = 2;
  first_field_write_if_different(&box1.header, &box2, NULL);
}

// a header that is not in a box
int first_field_read_kind(struct first_field_header* header) {
  return header->kind;
}

int first_field_standalone_header_ok(void) {
  struct first_field_header header = {.kind = 1, .flags = 0};
  return first_field_read_kind(&header);
}

struct first_field_header first_field_standalone = {.kind = 1, .flags = 0};
struct first_field_header* first_field_escaped;

// keeping the standalone header does not keep the box
void first_field_keep_standalone_header_bad(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  box->header.kind = 1;
  first_field_escaped =
      first_field_read_kind(&first_field_standalone) ==
              first_field_read_kind(&box->header)
          ? &first_field_standalone
          : &box->header;
}

// a function without a body given the header may release the box, but not the
// buffer held in another field, which it is not given
struct first_field_holder {
  struct first_field_header header;
  int* buffer;
};

void first_field_bump(struct first_field_header* header);

void first_field_bump_then_free_holder_bad(void) {
  struct first_field_holder* holder = malloc(sizeof(struct first_field_holder));
  if (holder == NULL) {
    return;
  }
  holder->header.kind = 1;
  holder->buffer = malloc(sizeof(int));
  first_field_bump(&holder->header);
  free(holder);
}

void first_field_bump_then_drop_buffer_bad(void) {
  struct first_field_holder* holder = malloc(sizeof(struct first_field_holder));
  if (holder == NULL) {
    return;
  }
  holder->header.kind = 1;
  holder->buffer = malloc(sizeof(int));
  first_field_bump(&holder->header);
  holder->buffer = NULL;
  free(holder);
}

// FN: the function without a body may release the box, so the box is not
// reported when it is dropped after the call
void FN_first_field_bump_then_drop_bad(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  box->fd = -1;
  first_field_bump(&box->header);
}

// realloc moves the whole box, given its address or the address of its header
void first_field_realloc_header_keeps_pointer_bad(void) {
  struct first_field_holder* holder = malloc(sizeof(struct first_field_holder));
  if (holder == NULL) {
    return;
  }
  holder->header.kind = 1;
  int* buffer = malloc(sizeof(int));
  if (buffer == NULL) {
    free(holder);
    return;
  }
  holder->buffer = buffer;
  free(buffer);
  struct first_field_holder* moved =
      realloc(&holder->header, sizeof(struct first_field_holder));
  if (moved == NULL) {
    free(holder);
    return;
  }
  *moved->buffer = 7;
  free(moved);
}

void first_field_realloc_holder_keeps_pointer_bad(void) {
  struct first_field_holder* holder = malloc(sizeof(struct first_field_holder));
  if (holder == NULL) {
    return;
  }
  holder->header.kind = 1;
  int* buffer = malloc(sizeof(int));
  if (buffer == NULL) {
    free(holder);
    return;
  }
  holder->buffer = buffer;
  free(buffer);
  struct first_field_holder* moved =
      realloc(holder, sizeof(struct first_field_holder));
  if (moved == NULL) {
    free(holder);
    return;
  }
  *moved->buffer = 7;
  free(moved);
}

void first_field_realloc_then_free_header_ok(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  box->header.kind = 1;
  struct first_field_box* moved = realloc(box, sizeof(struct first_field_box));
  if (moved == NULL) {
    free(box);
    return;
  }
  free(&moved->header);
}

void first_field_realloc_header_then_free_ok(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return;
  }
  box->header.kind = 1;
  struct first_field_box* moved =
      realloc(&box->header, sizeof(struct first_field_box));
  if (moved == NULL) {
    free(&box->header);
    return;
  }
  free(moved);
}

// FP: realloc copies the box, given the address of its header, but a read
// through the type of the header does not find the copied value
int FP_first_field_realloc_header_read_kind_ok(void) {
  struct first_field_box* box = malloc(sizeof(struct first_field_box));
  if (box == NULL) {
    return 0;
  }
  box->header.kind = 1;
  box->fd = -1;
  struct first_field_header* moved =
      realloc(&box->header, 2 * sizeof(struct first_field_box));
  if (moved == NULL) {
    free(box);
    return 0;
  }
  int kind = moved->kind;
  free(moved);
  if (kind != 1) {
    int* p = NULL;
    return *p;
  }
  return kind;
}

// five nested first fields: releasing the innermost one releases the box,
// directly or in a callee
struct first_field_level1 {
  struct first_field_header header;
};
struct first_field_level2 {
  struct first_field_level1 inner;
};
struct first_field_level3 {
  struct first_field_level2 inner;
};
struct first_field_level4 {
  struct first_field_level3 inner;
};
struct first_field_level5 {
  struct first_field_level4 inner;
  int tag;
};

int first_field_use_after_deep_free_bad(void) {
  struct first_field_level5* box = malloc(sizeof(struct first_field_level5));
  if (box == NULL) {
    return 0;
  }
  box->tag = 1;
  box->inner.inner.inner.inner.header.kind = 2;
  free(&box->inner.inner.inner.inner.header);
  return box->tag;
}

int first_field_use_after_deep_release_bad(void) {
  struct first_field_level5* box = malloc(sizeof(struct first_field_level5));
  if (box == NULL) {
    return 0;
  }
  box->tag = 1;
  box->inner.inner.inner.inner.header.kind = 2;
  first_field_release(&box->inner.inner.inner.inner.header);
  return box->tag;
}

// the box is private to container_of_first_field_private.c: only the address
// of its first field comes back here, without the type of the box
struct first_field_public_head;
struct first_field_public_head* first_field_private_make(void);

void first_field_private_drop_bad(void) { first_field_private_make(); }

void first_field_private_free_ok(void) { free(first_field_private_make()); }

struct first_field_public_head* first_field_private_forward_ok(void) {
  return first_field_private_make();
}

// a node linked into a list through its first field, after the node holding a
// given value: the position is computed from the address of that value, at a
// nonzero offset, so the caller does not see the link; the list owns the node
struct first_field_link {
  struct first_field_link* next;
  struct first_field_link* prev;
};

struct first_field_node {
  struct first_field_link link;
  struct first_field_header value;
  char name[1];
};

static void first_field_link_after(struct first_field_link* entry,
                                   struct first_field_link* pos) {
  entry->next = pos->next;
  entry->prev = pos;
  pos->next->prev = entry;
  pos->next = entry;
}

static struct first_field_node* first_field_node_of(
    struct first_field_header* value) {
  return (struct first_field_node*)((char*)value -
                                    offsetof(struct first_field_node, value));
}

static struct first_field_header* first_field_insert(
    struct first_field_link* pos, size_t len) {
  struct first_field_node* node =
      malloc(offsetof(struct first_field_node, name) + len + 1);
  if (node == NULL) {
    return NULL;
  }
  node->value.kind = 0;
  first_field_link_after(&node->link, pos);
  return &node->value;
}

struct first_field_header* first_field_insert_after_value_ok(
    struct first_field_header* value, size_t len) {
  return first_field_insert(&first_field_node_of(value)->link, len);
}

// the same, with the value written after the link
static struct first_field_header* first_field_insert_link_first(
    struct first_field_link* pos, size_t len) {
  struct first_field_node* node =
      malloc(offsetof(struct first_field_node, name) + len + 1);
  if (node == NULL) {
    return NULL;
  }
  first_field_link_after(&node->link, pos);
  node->value.kind = 0;
  return &node->value;
}

struct first_field_header* first_field_insert_link_first_after_value_ok(
    struct first_field_header* value, size_t len) {
  return first_field_insert_link_first(&first_field_node_of(value)->link, len);
}

// the same with a node of exactly the size of its type, and a last field
// written after the link
struct first_field_tagged_node {
  struct first_field_link link;
  struct first_field_header value;
  char* tag;
};

static struct first_field_header* first_field_insert_tagged(
    struct first_field_link* pos) {
  struct first_field_tagged_node* node =
      malloc(sizeof(struct first_field_tagged_node));
  if (node == NULL) {
    return NULL;
  }
  node->value.kind = 0;
  first_field_link_after(&node->link, pos);
  node->tag = NULL;
  return &node->value;
}

struct first_field_header* first_field_insert_exact_after_value_ok(
    struct first_field_header* value) {
  struct first_field_tagged_node* node =
      (struct first_field_tagged_node*)((char*)value -
                                        offsetof(struct first_field_tagged_node,
                                                 value));
  return first_field_insert_tagged(&node->link);
}

// FN: the node leaks with the local list it is linked into, but is not
// reported; neither is a node unlinked from the list or freed with a heap
// list after the same insertion
void FN_first_field_insert_into_local_list_bad(void) {
  struct first_field_link head = {&head, &head};
  first_field_insert(&head, 0);
}

// the only handle is the view: the leak is reported where it is dropped
struct first_field_link* first_field_new_link(void) {
  struct first_field_node* node = malloc(sizeof(struct first_field_node));
  if (node == NULL) {
    return NULL;
  }
  node->value.kind = 0;
  node->link.next = &node->link;
  node->link.prev = &node->link;
  return &node->link;
}

void first_field_new_link_drop_bad(void) { first_field_new_link(); }
