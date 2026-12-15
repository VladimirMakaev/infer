/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>

namespace latent_split_optional {

struct Cell {
  int key;
};

// empty whatever the key: the access below happens on both sides of the split
std::optional<int> empty_on_both_sides(Cell& cell) {
  if (cell.key == 0) {
    cell.key = 1;
  } else {
    cell.key = 2;
  }
  return {};
}

// where the split happens, outside a lambda, the access is reported
int empty_optional_on_both_sides_bad(Cell& cell) { return *empty_on_both_sides(cell); }

// an empty-optional access in a lambda is not reported there; the issue stays
// latent so that the caller, which knows the cell, reports it
int empty_optional_through_lambda_bad() {
  auto read = [](Cell& cell) { return *empty_on_both_sides(cell); };
  Cell cell{1};
  return read(cell);
}

// the report here is filtered by a source comment; the issue stays latent so
// that the caller, which knows the cell, reports it
int source_suppressed(Cell& cell) {
  return *empty_on_both_sides(cell); // @infer-ignore OPTIONAL_EMPTY_ACCESS
}

int source_suppressed_caller_bad() {
  Cell cell{1};
  return source_suppressed(cell);
}

} // namespace latent_split_optional
