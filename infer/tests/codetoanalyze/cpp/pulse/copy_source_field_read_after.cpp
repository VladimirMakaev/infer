/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <string>
#include <vector>

// Known false positives. An intermediate copy is reported as unnecessary when its source is not
// modified afterwards, and a later read of the source only counts against the advice when it reads
// a value the move would leave intact. A read of a moved part of the source (the size of its
// vector, a field handed to a callee by const reference, a read through a reference to the
// field) sees what the move empties, so the copy is needed, yet it is still advised against. The
// FP_ rows disappear when such reads of a moved part count as uses of the source; the _bad
// controls read nothing the move changes (a scalar, nothing, a field reassigned after the copy)
// and must stay reported.

namespace copy_source_field_read_after {

struct Record {
  std::vector<int> values;
  std::string name;
  int count;
};

Record make_record();
Record make_known_record() { return Record{std::vector<int>{3, 5, 7}, "abc", 1}; }
void consume_record(Record r);
void use_string(const std::string& s);

std::size_t FP_known_size_returned_ok() {
  Record r = make_known_record();
  consume_record(r);
  return r.values.size();
}

std::size_t FP_unknown_size_returned_ok() {
  Record r = make_record();
  consume_record(r);
  return r.values.size();
}

void FP_field_passed_by_const_ref_ok() {
  Record r = make_known_record();
  consume_record(r);
  use_string(r.name);
}

std::size_t FP_size_returned_through_alias_ok() {
  Record r = make_known_record();
  const std::vector<int>& alias = r.values;
  consume_record(r);
  return alias.size();
}

int scalar_returned_bad() {
  Record r = make_known_record();
  consume_record(r);
  return r.count;
}

int no_read_bad() {
  Record r = make_known_record();
  consume_record(r);
  return 0;
}

std::size_t size_of_reassigned_field_returned_bad() {
  Record r = make_known_record();
  consume_record(r);
  r.values.assign(2, 1);
  return r.values.size();
}

} // namespace copy_source_field_read_after
