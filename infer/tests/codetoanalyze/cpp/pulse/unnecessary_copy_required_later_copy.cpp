/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <string>

// Research probe: is a later copy of the source (into a by-value argument, a local, a field) a use
// of the source for the move advice given at an earlier copy? *_ok first copies are required.

namespace unnecessary_copy_required_later_copy {

struct Empty {};
struct Entry {
  std::string name;
  int id;
};

std::string make_text();
void consume_text(std::string s);
Empty consume_text_returning(std::string s);
std::size_t observe(const std::string& s);

void two_by_value_calls_first_ok_second_bad() {
  std::string key = make_text();
  consume_text(key);
  consume_text(key);
}

void returning_call_then_by_value_call_first_ok_second_bad() {
  std::string key = make_text();
  consume_text_returning(key);
  consume_text(key);
}

std::size_t by_value_call_then_const_ref_read_ok() {
  std::string key = make_text();
  consume_text(key);
  return observe(key);
}

std::size_t by_value_call_then_copy_into_local_ok() {
  std::string key = make_text();
  consume_text(key);
  std::string other = key;
  return observe(other);
}

Entry by_value_call_then_field_init_ok() {
  std::string key = make_text();
  consume_text(key);
  Entry e{key, 1};
  return e;
}

void single_by_value_call_bad() {
  std::string key = make_text();
  consume_text(key);
}

} // namespace unnecessary_copy_required_later_copy
