/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "first_field.h"

// unit_a.cpp declares a Record of its own
namespace {
struct Record {
  int kind;
  int size;
};
} // namespace

int written_field_read_b_ok(int kind) {
  const Record r = first_field_only<Record>(kind);
  return r.kind;
}

int unwritten_field_read_b_bad(int kind) {
  const Record r = first_field_only<Record>(kind);
  return r.size;
}
