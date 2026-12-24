/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdlib.h>

// writes every element of one row
void grid_fill_row(unsigned* out, unsigned width) {
  for (unsigned x = 0; x < width; ++x) {
    out[x] = x + 1;
  }
}

// writes every row of a width * height grid
void grid_fill(unsigned* out, unsigned width, unsigned height) {
  for (unsigned y = 0; y < height; ++y) {
    grid_fill_row(out + (size_t)y * width, width);
  }
}

unsigned grid_sum(const unsigned* cells, unsigned n) {
  unsigned sum = 0;
  for (unsigned i = 0; i < n; ++i) {
    sum += cells[i];
  }
  return sum;
}

// The helpers write every element before it is read, yet the read is reported
// as uninitialized: the caller has checked that the sizes are not zero, but the
// helpers' loops are still not known to write the elements that are read.
unsigned FP_sum_filled_grid_ok(unsigned width, unsigned height) {
  if (width == 0 || height == 0 || width > 4096 || height > 4096) {
    return 0;
  }
  unsigned n = width * height;
  unsigned* cells = malloc((size_t)n * sizeof(*cells));
  if (!cells) {
    return 0;
  }
  grid_fill(cells, width, height);
  unsigned v = grid_sum(cells, n);
  free(cells);
  return v;
}

unsigned FP_first_of_filled_row_ok(unsigned width) {
  if (width == 0 || width > 4096) {
    return 0;
  }
  unsigned* cells = malloc((size_t)width * sizeof(*cells));
  if (!cells) {
    return 0;
  }
  grid_fill_row(cells, width);
  unsigned v = cells[0];
  free(cells);
  return v;
}

// the same reads with constant sizes are not reported
unsigned sum_filled_constant_grid_ok(void) {
  unsigned* cells = malloc(6 * sizeof(*cells));
  if (!cells) {
    return 0;
  }
  grid_fill(cells, 3, 2);
  unsigned v = grid_sum(cells, 6);
  free(cells);
  return v;
}

unsigned first_of_filled_constant_row_ok(void) {
  unsigned* cells = malloc(3 * sizeof(*cells));
  if (!cells) {
    return 0;
  }
  grid_fill_row(cells, 3);
  unsigned v = cells[0];
  free(cells);
  return v;
}

// the same reads with nothing written
unsigned sum_unwritten_grid_bad(unsigned width, unsigned height) {
  if (width == 0 || height == 0 || width > 4096 || height > 4096) {
    return 0;
  }
  unsigned n = width * height;
  unsigned* cells = malloc((size_t)n * sizeof(*cells));
  if (!cells) {
    return 0;
  }
  unsigned v = grid_sum(cells, n);
  free(cells);
  return v;
}

unsigned first_of_unwritten_row_bad(unsigned width) {
  if (width == 0 || width > 4096) {
    return 0;
  }
  unsigned* cells = malloc((size_t)width * sizeof(*cells));
  if (!cells) {
    return 0;
  }
  unsigned v = cells[0];
  free(cells);
  return v;
}
