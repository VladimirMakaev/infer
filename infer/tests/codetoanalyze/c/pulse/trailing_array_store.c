/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

// A block with a trailing array of slots, some of which hold a pointer together with an index,
// as in a small arena of links kept at the end of an object.

struct slot_block {
  int size;
  intptr_t slots[];
};

struct slot_link {
  void* child;
  intptr_t next;
};

static struct slot_block* slot_block_create(size_t n) {
  struct slot_block* b = malloc(sizeof(struct slot_block) + n * sizeof(intptr_t));
  if (!b) {
    exit(1);
  }
  b->size = 0;
  return b;
}

// [b->slots + 1] is [&b->slots[1]]: what is stored there is part of the block.

struct slot_block* child_stored_through_slot_arithmetic_ok(void) {
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  ((struct slot_link*)(b->slots + 1))->child = child;
  return b;
}

struct slot_block* child_stored_through_reversed_slot_arithmetic_ok(void) {
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  ((struct slot_link*)(1 + b->slots))->child = child;
  return b;
}

struct slot_block* child_copied_through_slot_arithmetic_ok(void) {
  struct slot_block* b = slot_block_create(4);
  struct slot_link link = {malloc(8), 0};
  memcpy(b->slots + 1, &link, sizeof(link));
  return b;
}

struct slot_block* child_stored_through_computed_slot_ok(int slot) {
  if (slot < 0 || slot > 2) {
    // a link takes two slots out of four
    return NULL;
  }
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  ((struct slot_link*)(b->slots + slot))->child = child;
  return b;
}

struct slot_block* pointer_value_stored_through_slot_arithmetic_ok(void) {
  struct slot_block* b = slot_block_create(4);
  *(b->slots + 2) = (intptr_t)malloc(8);
  return b;
}

// the subscript forms were already understood

struct slot_block* child_stored_through_slot_subscript_ok(void) {
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  ((struct slot_link*)&b->slots[1])->child = child;
  return b;
}

struct pointer_block {
  int size;
  void* pointers[4];
};

struct pointer_block* pointer_stored_through_fixed_array_arithmetic_ok(void) {
  struct pointer_block* b = malloc(sizeof(struct pointer_block));
  if (!b) {
    exit(1);
  }
  *(b->pointers + 2) = malloc(8);
  return b;
}

// the element is still at the computed address

void* zero_step_is_the_array_ok(struct pointer_block* b) {
  void* child = malloc(8);
  if (b->pointers + 0 != b->pointers) {
    return NULL;
  }
  return child;
}

void* one_past_round_trip_is_the_array_ok(struct pointer_block* b) {
  void* child = malloc(8);
  if ((b->pointers + 4) - 4 != b->pointers) {
    return NULL;
  }
  return child;
}

void* one_past_is_the_one_past_subscript_ok(struct pointer_block* b) {
  void* child = malloc(8);
  if (b->pointers + 4 != &b->pointers[4]) {
    return NULL;
  }
  return child;
}

// real leaks through the same shapes

struct slot_block* child_never_stored_bad(void) {
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  b->slots[1] = 7;
  return b;
}

struct slot_block* child_overwritten_through_slot_arithmetic_bad(void) {
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  ((struct slot_link*)(b->slots + 1))->child = child;
  ((struct slot_link*)(b->slots + 1))->child = NULL;
  return b;
}

void block_with_stored_child_dropped_bad(void) {
  struct slot_block* b = slot_block_create(4);
  void* child = malloc(8);
  ((struct slot_link*)(b->slots + 1))->child = child;
}

// steps in bytes or in whole arrays are not steps in elements

void* byte_step_is_not_element_step_bad(struct pointer_block* b) {
  void* child = malloc(8);
  if ((void*)((unsigned char*)b->pointers + 1) != (void*)&b->pointers[1]) {
    return NULL;
  }
  return child;
}

void* whole_array_step_is_not_element_step_bad(struct pointer_block* b) {
  void* child = malloc(8);
  if ((void*)(&b->pointers + 1) != (void*)&b->pointers[1]) {
    return NULL;
  }
  return child;
}

// Pulse's pointer arithmetic has no unit: the byte step below and [b->pointers + 1] are both
// [b->pointers + 1] to it, and the element step makes that the address of [b->pointers[1]], so the
// branch where they differ is lost.
void* FN_byte_step_after_element_step_bad(struct pointer_block* b) {
  void* child = malloc(8);
  void** second = b->pointers + 1;
  (void)second;
  if ((void*)((unsigned char*)b->pointers + 1) != (void*)&b->pointers[1]) {
    return NULL;
  }
  return child;
}

struct wide_block {
  void* pointers[16];
};

struct wide_block* child_copied_at_byte_offset_then_cleared_bad(void) {
  struct wide_block* b = calloc(1, sizeof(struct wide_block));
  if (!b) {
    exit(1);
  }
  void* child = malloc(8);
  b->pointers[sizeof(void*)] = NULL;
  // the copy lands in pointers[1], not in pointers[sizeof(void*)]
  memcpy((unsigned char*)b->pointers + sizeof(void*), &child, sizeof(child));
  free(b->pointers[sizeof(void*)]);
  b->pointers[1] = NULL;
  return b;
}

// union members share their storage

union pointer_views {
  void* pointers[4];
  void* others[4];
};

union pointer_views* union_element_overwritten_through_other_member_bad(void) {
  union pointer_views* u = malloc(sizeof(union pointer_views));
  if (!u) {
    exit(1);
  }
  *(u->pointers + 1) = malloc(8);
  u->others[1] = NULL;
  return u;
}
