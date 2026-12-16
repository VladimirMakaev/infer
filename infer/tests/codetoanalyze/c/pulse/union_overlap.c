/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdlib.h>

// Infer models each member of a union as a field of its own: a store into one
// member leaves the old values of the others in their cells, and C copies a
// whole union member by member.

union cell {
  int* ptr;
  unsigned long bits;
};

union cell active_pointer_copied_ok() {
  union cell u;
  u.ptr = malloc(sizeof(int));
  union cell v = u;
  return v;
}

union cell FN_dormant_pointer_copied_leak_bad() {
  union cell u;
  u.ptr = malloc(sizeof(int));
  u.bits = 0;
  union cell v = u;
  return v;
}

// Stores into some bits, or into fields after a common initial sequence, keep
// the other members.
union pointer_bits {
  void* ptr;
  struct {
    unsigned long tag : 1;
  } low;
};

void aligned_pointer_cleared_low_bit_ok(void) {
  union pointer_bits u;
  u.ptr = malloc(16);
  u.low.tag = 0;
  free(u.ptr);
}

struct parts {
  void* ptr;
  int tag;
};

struct other_parts {
  void* ptr;
  int tag;
};

union common {
  struct parts a;
  struct other_parts b;
};

void common_prefix_survives_inner_write_ok(void) {
  union common u;
  u.a.ptr = malloc(16);
  u.b.tag = 0;
  free(u.a.ptr);
}

struct padded_word {
  unsigned long : 64;
  unsigned long word;
};

union offset {
  void* ptr;
  struct padded_word padded;
};

void unnamed_bitfield_offset_ok(void) {
  union offset u;
  u.ptr = malloc(16);
  u.padded.word = 0;
  free(u.ptr);
}

// The events of X11: a tag, and structs that all begin with it.
struct any_event {
  int type;
  long window;
};

struct key_event {
  int type;
  long window;
  int keycode;
};

union event {
  int type;
  struct any_event any;
  struct key_event key;
};

int event_tag_then_fields_ok(long w) {
  union event ev;
  ev.type = 2;
  ev.key.window = w;
  ev.key.keycode = 7;
  if (ev.type != 2) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// The same field of two members may be at different offsets.
struct natural {
  long tag;
  long check;
};

struct aligned {
  long tag;
  _Alignas(32) long check;
};

union alignment {
  struct natural a;
  struct aligned b;
};

int alignment_mismatch_bad(void) {
  union alignment u;
  u.b.check = 2;
  u.a.check = 0;
  u.b.check = 1;
  if (u.a.check == 0) {
    int* p = NULL;
    return *p;
  }
  return 1;
}

int alignment_mismatch_ok(void) {
  union alignment u;
  u.b.check = 2;
  u.a.check = 0;
  u.b.check = 1;
  if (u.a.check != 0) {
    int* p = NULL;
    return *p;
  }
  return 1;
}

// A store into one member does not overwrite the others in Infer's model.
struct view {
  long check;
};

union inner_view {
  long word;
  struct view view;
};

union outer_view {
  union inner_view inner;
};

int FP_nested_same_field_store_ok(void) {
  union outer_view src, dst;
  src.inner.word = 1;
  dst.inner.view.check = 0;
  dst.inner.word = src.inner.word;
  if (dst.inner.view.check == 0) {
    int* p = NULL;
    return *p;
  }
  return 1;
}

int FP_nested_constant_store_ok(void) {
  union outer_view dst;
  dst.inner.view.check = 0;
  dst.inner.word = 1;
  if (dst.inner.view.check == 0) {
    int* p = NULL;
    return *p;
  }
  return 1;
}
