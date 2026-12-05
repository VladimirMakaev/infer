/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* no system header: the host's are not for this target */
void* memset(void* s, int c, unsigned long n);

/* On s390x, __int128 is aligned to 8 bytes: [valid] is at offset 24 and [tail] at 32, against 32
   and 40 with natural alignment. */
struct target_layout {
  unsigned char tag;
  __int128 payload;
  unsigned char valid;
  void* tail;
};

int memset_up_to_tail_writes_valid_ok(void) {
  struct target_layout r;
  memset(&r, 0, __builtin_offsetof(struct target_layout, tail));
  return r.valid;
}

/* Known false negative: on a target whose layout is not computed, the first bytes count as the
   whole object */
int FN_memset_up_to_tail_keeps_tail_bad(void) {
  struct target_layout r;
  memset(&r, 0, __builtin_offsetof(struct target_layout, tail));
  return r.tail == 0;
}

int uninitialized_read_bad(void) {
  struct target_layout r;
  r.tag = 0;
  return r.valid;
}
