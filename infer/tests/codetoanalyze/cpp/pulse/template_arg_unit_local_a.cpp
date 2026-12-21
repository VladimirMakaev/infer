/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "template_arg_unit_local.h"

// the other unit is template_arg_unit_local_b.cpp
namespace template_arg_unit_local {
namespace {

struct Record {
  int kind;
  int size;
};

int* source() { return nullptr; }

// this unit's maker leaves kind unwritten
template <typename T>
struct Make {
  static T make(int size) {
    T value;
    value.size = size;
    return value;
  }
};

} // namespace

static int* static_source() { return nullptr; }

int whole_copy_read_a_ok(const unsigned char* at) {
  const Record r = load_whole<Record>(at);
  return r.size;
}

int written_field_read_a_ok(int kind) {
  const Record r = first_field_only<Record>(kind);
  return r.kind;
}

int unwritten_field_read_a_bad(int kind) {
  const Record r = first_field_only<Record>(kind);
  return r.size;
}

int member_written_field_read_a_ok(int kind) {
  const Record r = Maker<Record>::first_field_only(kind);
  return r.kind;
}

int tagged_written_field_read_a_ok(int kind) {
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

// this unit's source returns null
int null_source_deref_a_bad() { return *fetch<&source>(); }

// this unit's static source returns null too
int null_static_source_deref_a_bad() { return *fetch<&static_source>(); }

int template_made_field_read_a_bad(int size) {
  const SharedRecord r = made<Make, SharedRecord>(size);
  return r.kind;
}

int shared_written_field_read_a_ok(int kind) {
  const SharedRecord r = first_field_only<SharedRecord>(kind);
  return r.kind;
}

int shared_unwritten_field_read_a_bad(int kind) {
  const SharedRecord r = first_field_only<SharedRecord>(kind);
  return r.size;
}

} // namespace template_arg_unit_local
