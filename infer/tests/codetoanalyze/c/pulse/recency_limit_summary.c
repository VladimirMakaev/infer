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

void recency_write40(struct recency_huge* s) {
  W8(s, a);
  W8(s, b);
  W8(s, c);
  W8(s, d);
  W8(s, e);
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

// KNOWN LIMITATION: the callee's 40 edges are past the limit and it dropped
// none of them, but declaring the local adds 66 edges, so the caller's edges
// have already dropped some and none of them are kept next to the callee's.
int FN_callee40_read_y_bad(void) {
  struct recency_huge s;
  recency_write40(&s);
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

// the caller's NULL in s->p survives the callee's 32 edges
int callee32_keep_null_bad(struct recency_big* s) {
  s->p = NULL;
  recency_write32(s);
  return *s->p;
}

// KNOWN LIMITATION: the caller's edges kept next to the callee's 32 are the
// oldest ones, and the caller's next new field drops them.
int FN_callee32_then_new_field_keep_null_bad(struct recency_big* s) {
  s->p = NULL;
  recency_write32(s);
  s->y = 0;
  return *s->p;
}

// A callee that touches more than twice the limit of fields drops its oldest
// edges, so its summary forgets some fields it wrote. The caller's values for
// these fields must not come back.

#define P8(p) *p##0, *p##1, *p##2, *p##3, *p##4, *p##5, *p##6, *p##7

#define WP8(s, x)        \
  s->x##0 = &recency_gv; \
  s->x##1 = &recency_gv; \
  s->x##2 = &recency_gv; \
  s->x##3 = &recency_gv; \
  s->x##4 = &recency_gv; \
  s->x##5 = &recency_gv; \
  s->x##6 = &recency_gv; \
  s->x##7 = &recency_gv

#define WP64(s) \
  WP8(s, a);    \
  WP8(s, b);    \
  WP8(s, c);    \
  WP8(s, d);    \
  WP8(s, e);    \
  WP8(s, f);    \
  WP8(s, g);    \
  WP8(s, h)

int recency_gv;

struct recency_ptrs {
  int P8(a), P8(b), P8(c), P8(d), P8(e), P8(f), P8(g), P8(h);
  int* y;
  int* z;
};

void recency_ptrs_write64(struct recency_ptrs* s) { WP64(s); }

// the 65th field drops a0..d7
void recency_ptrs_write65(struct recency_ptrs* s) {
  WP64(s);
  s->y = &recency_gv;
}

// y is dropped, z is not written
void recency_ptrs_write65_y_first(struct recency_ptrs* s) {
  s->y = &recency_gv;
  WP64(s);
}

void recency_ptrs_write32(struct recency_ptrs* s) {
  WP8(s, a);
  WP8(s, b);
  WP8(s, c);
  WP8(s, d);
}

// 33 more fields after a 32-field callee
void recency_ptrs_chain65(struct recency_ptrs* s) {
  recency_ptrs_write32(s);
  WP8(s, e);
  WP8(s, f);
  WP8(s, g);
  WP8(s, h);
  s->y = &recency_gv;
}

int callee64_overwrites_null_ok(struct recency_ptrs* s) {
  s->a0 = NULL;
  recency_ptrs_write64(s);
  return *s->a0;
}

int callee65_overwrites_null_ok(struct recency_ptrs* s) {
  s->a0 = NULL;
  recency_ptrs_write65(s);
  return *s->a0;
}

int callee65_overwrites_freed_ok(struct recency_ptrs* s) {
  int* q = (int*)malloc(sizeof(int));
  if (q == NULL) {
    return 0;
  }
  s->a0 = q;
  free(q);
  recency_ptrs_write65(s);
  return *s->a0;
}

int callee65_writes_y_ok(void) {
  struct recency_ptrs s;
  recency_ptrs_write65_y_first(&s);
  return s.y != NULL;
}

// KNOWN LIMITATION: the callee's summary cannot tell which fields it dropped,
// so all of the caller's edges are dropped, z included.
int FN_callee65_read_unwritten_z_bad(void) {
  struct recency_ptrs s;
  recency_ptrs_write65_y_first(&s);
  return s.z != NULL;
}

int chain65_overwrites_null_ok(struct recency_ptrs* s) {
  s->a0 = NULL;
  recency_ptrs_chain65(s);
  return *s->a0;
}

// A callee's map that dropped edges can shrink back to the limit when two of
// its array indices turn out to be equal, in the callee or once the caller
// passes the same value for both. It still lacks the elements it dropped, so
// the caller's older values must not come back.

#define SET10(s, d, v) \
  s->slots[d##0] = v;  \
  s->slots[d##1] = v;  \
  s->slots[d##2] = v;  \
  s->slots[d##3] = v;  \
  s->slots[d##4] = v;  \
  s->slots[d##5] = v;  \
  s->slots[d##6] = v;  \
  s->slots[d##7] = v;  \
  s->slots[d##8] = v;  \
  s->slots[d##9] = v

// elements 1 to 62
#define SET62(s, v)  \
  s->slots[1] = v;   \
  s->slots[2] = v;   \
  s->slots[3] = v;   \
  s->slots[4] = v;   \
  s->slots[5] = v;   \
  s->slots[6] = v;   \
  s->slots[7] = v;   \
  s->slots[8] = v;   \
  s->slots[9] = v;   \
  SET10(s, 1, v);    \
  SET10(s, 2, v);    \
  SET10(s, 3, v);    \
  SET10(s, 4, v);    \
  SET10(s, 5, v);    \
  s->slots[60] = v;  \
  s->slots[61] = v;  \
  s->slots[62] = v

struct recency_slots {
  int* slots[66];
};

// 63 writes, then the addresses of elements i and j, which are not accessed:
// element 0 is dropped; the callers pass the same value as i and j
void recency_slots_write63_address2(struct recency_slots* s, int i, int j) {
  s->slots[0] = &recency_gv;
  SET62(s, &recency_gv);
  int** pi = &s->slots[i];
  int** pj = &s->slots[j];
}

// 65 writes: element 0 is dropped, and the callee learns that i == j
void recency_slots_write65_equal(struct recency_slots* s, int i, int j) {
  s->slots[0] = &recency_gv;
  SET62(s, &recency_gv);
  s->slots[i] = &recency_gv;
  s->slots[j] = &recency_gv;
  if (i != j) {
    abort();
  }
}

int slots_translated_overwrites_null_ok(struct recency_slots* s, int k) {
  s->slots[0] = NULL;
  recency_slots_write63_address2(s, k, k);
  return *s->slots[0];
}

int slots_canonicalized_overwrites_null_ok(struct recency_slots* s) {
  s->slots[0] = NULL;
  recency_slots_write65_equal(s, 63, 63);
  return *s->slots[0];
}

// KNOWN LIMITATION: the callee dropped edges, so the caller's are dropped too.
int FN_slots_translated_keep_null_bad(struct recency_slots* s, int k) {
  s->slots[65] = NULL;
  recency_slots_write63_address2(s, k, k);
  return *s->slots[65];
}

int FN_slots_canonicalized_keep_null_bad(struct recency_slots* s) {
  s->slots[65] = NULL;
  recency_slots_write65_equal(s, 63, 63);
  return *s->slots[65];
}

// 40 elements other than element 0
void recency_slots_write40(struct recency_slots* s) {
  SET10(s, 1, &recency_gv);
  SET10(s, 2, &recency_gv);
  SET10(s, 3, &recency_gv);
  SET10(s, 4, &recency_gv);
}

// 8 elements other than element 0
void recency_slots_write8(struct recency_slots* s) {
  s->slots[10] = &recency_gv;
  s->slots[11] = &recency_gv;
  s->slots[12] = &recency_gv;
  s->slots[13] = &recency_gv;
  s->slots[14] = &recency_gv;
  s->slots[15] = &recency_gv;
  s->slots[16] = &recency_gv;
  s->slots[17] = &recency_gv;
}

// KNOWN LIMITATION: i and j collapse onto element 40, which the callee kept,
// so its edges fall below the limit and the caller's element 0 fills the room
// again, although the callee overwrote it before dropping it.
int FP_slots_collapse_below_limit_ok(struct recency_slots* s) {
  s->slots[0] = NULL;
  recency_slots_write63_address2(s, 40, 40);
  return *s->slots[0];
}

// the caller's edges now miss some of the callee's writes: a later callee with
// more edges than the limit must not keep their stale element 0
int slots_collapse_then_callee40_ok(struct recency_slots* s) {
  s->slots[0] = NULL;
  recency_slots_write63_address2(s, 40, 40);
  recency_slots_write40(s);
  return *s->slots[0];
}

// KNOWN LIMITATION: same as above, a later callee below the limit keeps it
int FP_slots_collapse_then_callee8_ok(struct recency_slots* s) {
  s->slots[0] = NULL;
  recency_slots_write63_address2(s, 40, 40);
  recency_slots_write8(s);
  return *s->slots[0];
}

struct recency_flags {
  int slots[66];
};

void recency_flags_write65_equal(struct recency_flags* s, int i, int j, int first) {
  s->slots[0] = first;
  SET62(s, 1);
  s->slots[i] = 1;
  s->slots[j] = 1;
  if (i != j) {
    abort();
  }
}

// KNOWN LIMITATION: the callee wrote 0 over the caller's 1 but dropped that
// edge, so the value is unknown here.
int FP_slots_stale_flag_ok(struct recency_flags* s) {
  s->slots[0] = 1;
  recency_flags_write65_equal(s, 63, 63, 0);
  if (s->slots[0]) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// the callee wrote 1 over the caller's 0: the caller's 0 must not come back
int slots_stale_flag_bad(struct recency_flags* s) {
  s->slots[0] = 0;
  recency_flags_write65_equal(s, 63, 63, 1);
  if (s->slots[0]) {
    int* p = NULL;
    return *p;
  }
  return 0;
}
