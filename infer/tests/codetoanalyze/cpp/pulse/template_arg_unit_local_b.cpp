/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "template_arg_unit_local.h"

// the other unit is template_arg_unit_local_a.cpp
namespace template_arg_unit_local {
namespace {

struct Record {
  int kind;
  int size;
};

int value = 0;

int* source() { return &value; }

// this unit's maker writes kind
template <typename T>
struct Make {
  static T make(int kind) {
    T value;
    value.kind = kind;
    return value;
  }
};

} // namespace

static int* static_source() { return &value; }

int whole_copy_read_b_ok(const unsigned char* at) {
  const Record r = load_whole<Record>(at);
  return r.size;
}

int written_field_read_b_ok(int kind) {
  const Record r = first_field_only<Record>(kind);
  return r.kind;
}

int unwritten_field_read_b_bad(int kind) {
  const Record r = first_field_only<Record>(kind);
  return r.size;
}

int member_written_field_read_b_ok(int kind) {
  const Record r = Maker<Record>::first_field_only(kind);
  return r.kind;
}

int tagged_written_field_read_b_ok(int kind) {
  const Record r = first_field_only_tagged<Record,
                                           LongTag,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int,
                                           int>(kind);
  return r.kind;
}

// this unit's source returns a valid pointer
int valid_source_deref_b_ok() { return *fetch<&source>(); }

// this unit's static source returns a valid pointer too
int valid_static_source_deref_b_ok() { return *fetch<&static_source>(); }

int template_made_field_read_b_ok(int kind) {
  const SharedRecord r = made<Make, SharedRecord>(kind);
  return r.kind;
}

int shared_written_field_read_b_ok(int kind) {
  const SharedRecord r = first_field_only<SharedRecord>(kind);
  return r.kind;
}

int shared_unwritten_field_read_b_bad(int kind) {
  const SharedRecord r = first_field_only<SharedRecord>(kind);
  return r.size;
}

} // namespace template_arg_unit_local
