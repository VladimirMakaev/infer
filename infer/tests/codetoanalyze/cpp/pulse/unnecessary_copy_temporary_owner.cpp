/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <string>
#include <vector>

namespace unnecessary_copy_temporary_owner {

struct Frame {
  std::vector<int> data;
  std::string name;
};

// no body: the returned owner may share the frame with owners kept elsewhere
std::shared_ptr<const Frame> get_frame(int i);

// The temporary owner dies at the end of the declaration, so `const auto&` would dangle unless
// some owner Pulse cannot see keeps the frame alive, and a const pointee cannot be moved from.
size_t copy_member_through_temporary_owner_ok(int i) {
  const auto data = get_frame(i)->data;
  return data.size();
}

size_t copy_string_member_through_temporary_owner_ok(int i) {
  const auto name = get_frame(i)->name;
  return name.size();
}

// A named owner keeps the frame alive until the end of the scope: a reference would do.
size_t copy_member_through_named_owner_bad(int i) {
  const auto frame = get_frame(i);
  const auto data = frame->data;
  return data.size();
}

} // namespace unnecessary_copy_temporary_owner
