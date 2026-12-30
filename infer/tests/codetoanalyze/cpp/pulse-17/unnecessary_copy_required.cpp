/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <filesystem>
#include <optional>
#include <string>
#include <vector>

// Copies that are required although they look unnecessary, next to the genuine unnecessary copies
// that must still be reported.

namespace unnecessary_copy_required_17 {

std::string make_text();

struct Record {
  std::string name;
  std::vector<int> values;
};

Record make_record();
std::vector<Record> make_records();
std::optional<Record> maybe_record();
std::size_t observe(const std::string& s);

// The source is returned by reference from a temporary that is destroyed at the end of the full
// expression: a reference would dangle, only moving avoids the copy.
std::size_t FP_copy_from_library_member_of_temporary_ok() {
  std::filesystem::path p =
      std::filesystem::path(make_text()).replace_extension(".x");
  return p.native().size();
}

struct PathLike {
  std::string text;
};

PathLike make_path();

std::size_t copy_from_named_local_bad() {
  PathLike source = make_path();
  PathLike p = source;
  return p.text.size() + source.text.size();
}

// Moving the optional moves the value that the copy was taken from.
std::size_t FP_optional_value_copied_then_optional_moved_ok() {
  std::optional<Record> pending = maybe_record();
  if (!pending) {
    return 0;
  }
  Record r = *pending;
  std::optional<Record> queued = std::move(pending);
  return r.name.size() + (queued ? 1 : 0);
}

std::size_t element_copied_then_unrelated_append_bad() {
  std::vector<Record> items = make_records();
  std::vector<Record> others = make_records();
  std::string id = items[0].name;
  others.push_back(make_record());
  return observe(id) + items.size() + others.size();
}

} // namespace unnecessary_copy_required_17
