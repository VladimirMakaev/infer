/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// Pulse keeps a bounded number of edges per address (--pulse-recency-limit, 32
// by default). Applying a callee's summary merges the callee's edges on an
// address with the caller's. The caller's edges that the callee never touches
// must survive that merge, up to twice the limit, as they do when the caller
// adds edges itself.

#define F8(p) p##0, p##1, p##2, p##3, p##4, p##5, p##6, p##7

#define W8(s, x) \
  s->x##0 = 0;   \
  s->x##1 = 0;   \
  s->x##2 = 0;   \
  s->x##3 = 0;   \
  s->x##4 = 0;   \
  s->x##5 = 0;   \
  s->x##6 = 0;   \
  s->x##7 = 0

// 34 fields: declaring a local adds 34 edges.
struct recency_big {
  int F8(a), F8(b), F8(c), F8(d);
  int y;
  int* p;
};

void recency_write32(struct recency_big* s) {
  W8(s, a);
  W8(s, b);
  W8(s, c);
  W8(s, d);
}

// d7 is not written
void recency_write31(struct recency_big* s) {
  W8(s, a);
  W8(s, b);
  W8(s, c);
  s->d0 = 0;
  s->d1 = 0;
  s->d2 = 0;
  s->d3 = 0;
  s->d4 = 0;
  s->d5 = 0;
  s->d6 = 0;
}

void recency_write2(struct recency_big* s) {
  s->a0 = 0;
  s->a1 = 0;
}

int no_callee_read_y_bad(void) {
  struct recency_big s;
  return s.y;
}

// the callee's 32 edges alone fill the merge
int callee32_read_y_bad(void) {
  struct recency_big s;
  recency_write32(&s);
  return s.y;
}

// the callee's 31 edges and the caller's newest edges fill the merge; d7 is
// one of the caller's older edges
int callee31_read_unwritten_d7_bad(void) {
  struct recency_big s;
  recency_write31(&s);
  return s.d7;
}

int callee31_read_y_bad(void) {
  struct recency_big s;
  recency_write31(&s);
  return s.y;
}

int callee2_read_unwritten_d7_bad(void) {
  struct recency_big s;
  recency_write2(&s);
  return s.d7;
}

// the edge from s.p to the allocation must survive the call
void callee32_keep_allocation_ok(void) {
  struct recency_big s;
  s.p = (int*)malloc(sizeof(int));
  recency_write32(&s);
  free(s.p);
}

// so must the value of s.y
int callee32_keep_flag_ok(void) {
  struct recency_big s;
  s.y = 0;
  recency_write32(&s);
  if (s.y) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int callee32_written_after_ok(void) {
  struct recency_big s;
  recency_write32(&s);
  s.y = 1;
  return s.y;
}

// 66 fields: more than twice the limit.
struct recency_huge {
  int F8(a), F8(b), F8(c), F8(d), F8(e), F8(f), F8(g), F8(h);
  int y;
  int z;
};

void recency_write64(struct recency_huge* s) {
  W8(s, a);
  W8(s, b);
  W8(s, c);
  W8(s, d);
  W8(s, e);
  W8(s, f);
  W8(s, g);
  W8(s, h);
}

void recency_write16(struct recency_huge* s) {
  W8(s, a);
  W8(s, b);
}

// KNOWN LIMITATION: the callee's 64 edges leave no room for the caller's
// within twice the limit.
int FN_callee64_read_y_bad(void) {
  struct recency_huge s;
  recency_write64(&s);
  return s.y;
}

int callee16_read_y_bad(void) {
  struct recency_huge s;
  recency_write16(&s);
  return s.y;
}

int callee16_read_h7_bad(void) {
  struct recency_huge s;
  recency_write16(&s);
  return s.h7;
}

// KNOWN LIMITATION: declaring the local adds 66 edges, and going past twice
// the limit drops the oldest ones before any call is made.
int FN_callee16_read_c0_bad(void) {
  struct recency_huge s;
  recency_write16(&s);
  return s.c0;
}

int FN_no_callee_read_a0_bad(void) {
  struct recency_huge s;
  return s.a0;
}

int no_callee_huge_read_y_bad(void) {
  struct recency_huge s;
  return s.y;
}
