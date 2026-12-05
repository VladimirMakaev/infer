/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <string.h>

/* With -fpack-struct=1, [valid] is at offset 5 and [tail] at 6, against 8 and 16 unpacked. */
struct packed_flags {
  unsigned char tag;
  unsigned payload;
  unsigned char valid;
  void* tail;
};

int memset_up_to_tail_writes_valid_ok(void) {
  struct packed_flags s;
  memset(&s, 0, offsetof(struct packed_flags, tail));
  return s.valid;
}

/* Known false negative: the first bytes count as the whole object under a packing flag. */
int FN_memset_up_to_tail_keeps_tail_bad(void) {
  struct packed_flags s;
  memset(&s, 0, offsetof(struct packed_flags, tail));
  return s.tail == NULL;
}

int uninitialized_read_bad(void) {
  struct packed_flags s;
  s.tag = 0;
  return s.valid;
}
