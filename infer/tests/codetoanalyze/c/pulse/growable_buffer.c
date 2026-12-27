/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

// A character buffer that starts zero-initialised: [data] is NULL until the
// first append, which grows the buffer before it writes to it. When
// [size == cap == 0], the path that writes without growing needs
// [size + n + 1 <= cap], which only [n == SIZE_MAX] satisfies, by wrapping
// around, and the earlier test sends that [n] to the [oom] path. Pulse does
// not wrap: that path needs [n == -1], outside the range of [size_t], so it is
// infeasible.

struct growable_buffer {
  char* data;
  size_t size;
  size_t cap;
  int oom;
};

static void growable_buffer_append(struct growable_buffer* b,
                                   const char* s,
                                   size_t n) {
  if (b->oom || n == 0) {
    return;
  }
  if (n > SIZE_MAX - 1 - b->size) {
    b->oom = 1;
    return;
  }
  size_t need = b->size + n + 1;
  if (need > b->cap) {
    size_t cap = b->cap == 0 ? 32 : b->cap;
    while (cap < need) {
      cap *= 2;
    }
    char* data = realloc(b->data, cap);
    if (data == NULL) {
      b->oom = 1;
      return;
    }
    b->data = data;
    b->cap = cap;
  }
  memcpy(b->data + b->size, s, n);
  b->size += n;
  b->data[b->size] = 0;
}

static void growable_buffer_append_cstr(struct growable_buffer* b,
                                        const char* s) {
  growable_buffer_append(b, s, strlen(s));
}

void zero_init_then_append_ok(void) {
  struct growable_buffer b = {0};
  growable_buffer_append_cstr(&b, "abc");
  growable_buffer_append_cstr(&b, "def");
  free(b.data);
}

void zero_init_then_append_unknown_ok(const char* s) {
  struct growable_buffer b = {0};
  growable_buffer_append_cstr(&b, s);
  growable_buffer_append_cstr(&b, "/");
  free(b.data);
}

static void append_dir(struct growable_buffer* b, const char* dir) {
  growable_buffer_append_cstr(b, dir);
}

void dir_then_file_ok(const char* dir, const char* file) {
  struct growable_buffer path = {0};
  append_dir(&path, dir);
  growable_buffer_append_cstr(&path, file);
  free(path.data);
}

static void growable_buffer_append_span(struct growable_buffer* b,
                                        const char* s,
                                        const char* accept) {
  growable_buffer_append(b, s, strspn(s, accept));
}

void zero_init_then_append_span_ok(const char* s) {
  struct growable_buffer b = {0};
  growable_buffer_append_span(&b, s, "abc");
  free(b.data);
}

void growable_buffer_show_length(int length);

// converting [n] elsewhere does not widen the [n] that is appended: it was
// read as a [size_t], so the path that writes without growing stays infeasible
void converted_elsewhere_then_append_ok(const char* s) {
  struct growable_buffer b = {0};
  size_t n = strlen(s);
  int shown = (int)n;
  growable_buffer_show_length(shown);
  growable_buffer_append(&b, s, n);
  free(b.data);
}

static void growable_buffer_append_shown(struct growable_buffer* b,
                                         const char* s) {
  size_t n = strlen(s);
  int shown = (int)n;
  growable_buffer_show_length(shown);
  growable_buffer_append(b, s, n);
}

// the same with the conversion in the callee: applying its summary to the
// empty buffer, this call sees the callee's [n] as a fresh value, not one
// marked as converted, so the range of [n] still prunes the write. In neither
// test is a contradicted range dropped on the path of the write.
void converted_in_callee_then_append_ok(const char* s) {
  struct growable_buffer b = {0};
  growable_buffer_append_shown(&b, s);
  free(b.data);
}

// writes only if the string fits, without growing the buffer
static void growable_buffer_fill_if_room(struct growable_buffer* b,
                                         const char* s) {
  size_t n = strlen(s);
  if (b->size + n + 1 <= b->cap) {
    memcpy(b->data + b->size, s, n);
    b->size += n;
    b->data[b->size] = 0;
  }
}

void zero_init_then_fill_if_room_ok(void) {
  struct growable_buffer b = {0};
  growable_buffer_fill_if_room(&b, "abc");
}

static char growable_buffer_first(struct growable_buffer* b) {
  return b->data[0];
}

void read_unappended_bad(void) {
  struct growable_buffer b = {0};
  char c = growable_buffer_first(&b);
  free(b.data);
}

// the capacity says the buffer was grown, so the append writes to the NULL
// [data]
void capacity_without_data_bad(void) {
  struct growable_buffer b = {0};
  b.cap = 64;
  growable_buffer_append_cstr(&b, "abc");
  free(b.data);
}

unsigned growable_buffer_input(void);

static void growable_buffer_store_if_room(unsigned cap, unsigned* out) {
  unsigned n = growable_buffer_input();
  if (n != 0 && n + 1 <= cap) {
    *out = n;
  }
}

// expected FN, an unsigned sum that wraps inside the callee: with [cap == 0],
// [n + 1 <= cap] holds only when [n + 1] wraps around to 0, which Pulse does
// not model
void FN_wrapped_sum_in_callee_bad(void) { growable_buffer_store_if_room(0, 0); }

static void growable_buffer_store_if_room_no_wrap(unsigned cap, unsigned* out) {
  unsigned n = growable_buffer_input();
  if (n != 0 && n != ~0u && n + 1 <= cap) {
    *out = n;
  }
}

void unwrapped_sum_in_callee_ok(void) {
  growable_buffer_store_if_room_no_wrap(0, 0);
}
