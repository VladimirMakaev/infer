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

// no body, takes the owner by value
void consume(std::shared_ptr<const Frame> frame);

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

// The by-value argument is a temporary copy of the named owner, which outlives it.
size_t named_owner_then_pass_by_value_bad(int i) {
  const auto frame = get_frame(i);
  const auto data = frame->data;
  consume(frame);
  return data.size();
}

// The explicit copy is a temporary too; the named owner still keeps the frame alive.
size_t named_owner_then_temporary_copy_bad(int i) {
  const auto frame = get_frame(i);
  const auto data = frame->data;
  size_t n = std::shared_ptr<const Frame>(frame)->name.size();
  return data.size() + n;
}

// The result of shared_from_this() owns `this`, which the caller keeps alive for the whole call:
// a copy of a member, read through that temporary or not, could be a reference.
struct Tracker : std::enable_shared_from_this<Tracker> {
  Frame current;

  size_t copy_member_then_shared_from_this_bad() {
    const auto data = current.data;
    long n = shared_from_this().use_count();
    return data.size() + n;
  }

  size_t copy_through_shared_from_this_bad() {
    const auto data = shared_from_this()->current.data;
    return data.size();
  }
};

} // namespace unnecessary_copy_temporary_owner
