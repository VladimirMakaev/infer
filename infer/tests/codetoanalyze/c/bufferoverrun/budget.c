/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* The work budget that --timeout sets for the buffer-overrun analysis. This file is analysed here at
   the default timeout and in ../bufferoverrun-budget with --timeout 0.1: there the budget still
   covers the short procedures, but not budget_beyond_bad, whose report only appears here. */

#define X10(s) s s s s s s s s s s
#define X100(s) X10(X10(s))
#define X1000(s) X10(X100(s))

int budget_control_bad(void) {
  int a[4];
  a[10] = 0;
  return a[0];
}

int budget_control_ok(void) {
  int a[4];
  a[0] = 0;
  return a[0];
}

/* 1800 cheap straight-line statements before the overrun: the analysis takes a few milliseconds and
   stays within the budget of a small timeout */
unsigned budget_late_bounds_bad(unsigned v) {
  X1000(v ^= 3U;)
  X100(v ^= 5U; v ^= 7U; v ^= 9U; v ^= 11U; v ^= 13U; v ^= 15U; v ^= 17U; v ^= 19U;)
  unsigned a[4];
  a[10] = v;
  return a[0];
}

#define F10(p) int p##0, p##1, p##2, p##3, p##4, p##5, p##6, p##7, p##8, p##9;
struct budget_wide {
  F10(a) F10(b) F10(c) F10(d) F10(e) F10(f) F10(g) F10(h) F10(i) F10(j)
};

#define W10(p)                                                                 \
  w->p##0 = 1; w->p##1 = 1; w->p##2 = 1; w->p##3 = 1; w->p##4 = 1;             \
  w->p##5 = 1; w->p##6 = 1; w->p##7 = 1; w->p##8 = 1; w->p##9 = 1;

/* writes the 100 fields of *w: each call copies them into the caller's state */
void budget_touch_fields(struct budget_wide* w) {
  W10(a) W10(b) W10(c) W10(d) W10(e) W10(f) W10(g) W10(h) W10(i) W10(j)
}

/* 300 calls copying 100 locations each: more work than the budget of --timeout 0.1 (and more time
   than 0.1 s, so the wall clock would stop it too), well within the default one */
int budget_beyond_bad(struct budget_wide* w) {
  X100(budget_touch_fields(w);)
  X100(budget_touch_fields(w);)
  X100(budget_touch_fields(w);)
  int a[4];
  a[10] = 0;
  return a[0];
}
