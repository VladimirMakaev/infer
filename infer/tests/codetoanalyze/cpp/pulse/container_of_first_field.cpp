/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <fcntl.h>
#include <stdlib.h>
#include <unistd.h>

// The first member of a class without bases is at offset 0: a pointer to it is
// a pointer to the whole object, and reinterpret_cast gives the object back.
namespace container_of_first_field {

struct Counted {
  int refs;
  int fd;
};

int* open_counted_view() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return nullptr;
  }
  Counted* c = new Counted();
  c->fd = fd;
  c->refs = 1;
  return &c->refs;
}

void close_counted_view(int* view) {
  Counted* c = reinterpret_cast<Counted*>(view);
  close(c->fd);
  delete c;
}

void use_counted_view_ok() {
  int* view = open_counted_view();
  if (view != nullptr) {
    close_counted_view(view);
  }
}

void close_counted_view_inline_ok() {
  int* view = open_counted_view();
  if (view != nullptr) {
    Counted* c = reinterpret_cast<Counted*>(view);
    close(c->fd);
    delete c;
  }
}

void drop_counted_view_bad() { open_counted_view(); }

void delete_counted_without_close_bad() {
  int* view = open_counted_view();
  if (view != nullptr) {
    delete reinterpret_cast<Counted*>(view);
  }
}

struct Header {
  int kind;
};

struct Session {
  Header header;
  int fd;
};

Header* open_session_header() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return nullptr;
  }
  Session* s = new Session();
  s->header.kind = 1;
  s->fd = fd;
  return &s->header;
}

void close_session(Header* header) {
  Session* s = reinterpret_cast<Session*>(header);
  close(s->fd);
  delete s;
}

void use_session_header_ok() {
  Header* header = open_session_header();
  if (header != nullptr) {
    close_session(header);
  }
}

void drop_session_header_bad() {
  Header* header = open_session_header();
  if (header != nullptr) {
    header->kind = 2;
  }
}

// a leading unnamed bit-field puts the header at a nonzero offset: freeing the
// header does not free the object
struct AfterBits {
  unsigned int : 32;
  Header header;
  int fd;
};

void free_header_after_bits_bad() {
  AfterBits* box = static_cast<AfterBits*>(malloc(sizeof(AfterBits)));
  if (box == nullptr) {
    return;
  }
  box->header.kind = 1;
  free(&box->header);
}

struct Empty {};

struct EmptyFirst {
  [[no_unique_address]] Empty tag;
  int fd;
};

// FP: [[no_unique_address]] puts the second member at offset 0 too, but only a
// first member without attributes is known to share the address of the object
void FP_free_overlapping_member_ok() {
  EmptyFirst* box = static_cast<EmptyFirst*>(malloc(sizeof(EmptyFirst)));
  if (box == nullptr) {
    return;
  }
  box->fd = 1;
  free(&box->fd);
}

} // namespace container_of_first_field
