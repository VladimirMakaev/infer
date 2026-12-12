/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// heap buffers filled by helpers, one element or one row at a time

static void fill_n(unsigned* out, unsigned n) {
  for (unsigned i = 0; i < n; i++) {
    out[i] = i;
  }
}

static unsigned sum_n(const unsigned* v, unsigned n) {
  unsigned s = 0;
  for (unsigned i = 0; i < n; i++) {
    s += v[i];
  }
  return s;
}

// [fill_n] writes nothing when [n <= 0], which for an unsigned [n] means [n == 0]

unsigned fill_after_nonzero_check_ok(unsigned n) {
  if (n == 0 || n > 64) {
    return 0;
  }
  unsigned* a = malloc(n * sizeof(unsigned));
  if (!a) {
    return 0;
  }
  fill_n(a, n);
  unsigned v = a[0];
  free(a);
  return v;
}

unsigned fill_maybe_nothing_bad(unsigned n) {
  unsigned* a = malloc(4 * sizeof(unsigned));
  if (!a) {
    return 0;
  }
  fill_n(a, n); // writes nothing when n == 0
  unsigned v = a[0];
  free(a);
  return v;
}

unsigned never_filled_after_nonzero_check_bad(unsigned n) {
  if (n == 0 || n > 64) {
    return 0;
  }
  unsigned* a = malloc(n * sizeof(unsigned));
  if (!a) {
    return 0;
  }
  unsigned v = a[0];
  free(a);
  return v;
}

static void fill_rows(unsigned* v, unsigned w, unsigned h) {
  for (unsigned y = 0; y < h; y++) {
    fill_n(v + (size_t)y * w, w);
  }
}

// no rows are written when [h == 0], but then [w * h == 0] and nothing is read either

unsigned fill_rows_then_sum_ok(unsigned w, unsigned h) {
  const unsigned n = w * h;
  unsigned* v = malloc((size_t)n * sizeof(unsigned));
  if (!v) {
    return 0;
  }
  fill_rows(v, w, h);
  unsigned s = sum_n(v, n);
  free(v);
  return s;
}

// a store through a pointer computed from the buffer, like [v + y * w], is not a store into the
// buffer itself: here no row starts at the buffer, so it still looks uninitialized

static void fill_rows_from(unsigned* v, unsigned w, unsigned y0, unsigned y1) {
  for (unsigned y = y0; y < y1; y++) {
    fill_n(v + (size_t)y * w, w);
  }
}

unsigned FP_fill_rows_from_first_ok() {
  unsigned* v = malloc(2 * sizeof(unsigned));
  if (!v) {
    return 0;
  }
  fill_rows_from(v, 1, 0, 2);
  unsigned r = v[0];
  free(v);
  return r;
}

unsigned fill_rows_from_maybe_empty_bad(unsigned y0, unsigned y1) {
  unsigned* v = malloc(4 * sizeof(unsigned));
  if (!v) {
    return 0;
  }
  fill_rows_from(v, 1, y0, y1); // writes nothing when y0 >= y1
  unsigned r = v[0];
  free(v);
  return r;
}

unsigned FP_fill_row_through_offset_ok() {
  unsigned* a = malloc(4 * sizeof(unsigned));
  if (!a) {
    return 0;
  }
  fill_n(a + 2, 2);
  unsigned v = a[2];
  free(a);
  return v;
}

unsigned fill_row_through_offset_read_other_element_bad() {
  unsigned* a = malloc(4 * sizeof(unsigned));
  if (!a) {
    return 0;
  }
  fill_n(a + 2, 2);
  unsigned v = a[0];
  free(a);
  return v;
}

unsigned store_through_offset_other_buffer_bad() {
  unsigned* a = malloc(4 * sizeof(unsigned));
  unsigned* b = malloc(4 * sizeof(unsigned));
  if (!a || !b) {
    free(a);
    free(b);
    return 0;
  }
  unsigned* p = b + 2;
  p[0] = 7;
  unsigned v = a[0];
  free(a);
  free(b);
  return v;
}

unsigned store_through_offset_read_other_element_bad() {
  unsigned* a = malloc(4 * sizeof(unsigned));
  if (!a) {
    return 0;
  }
  unsigned* p = a + 2;
  p[0] = 7;
  unsigned v = a[0];
  free(a);
  return v;
}
