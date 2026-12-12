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
  int count;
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

// no body: the returned owner may be the only one, or share the frame
std::shared_ptr<Frame> find_frame(int i);

// The named owner dies at the end of the if statement, before `name` is used: a reference to the
// member would dangle unless some owner Pulse cannot see keeps the frame alive.
size_t copy_assigned_member_outlives_named_owner_ok(int i) {
  std::string name = "unknown";
  if (const auto frame = find_frame(i)) {
    if (!frame->name.empty()) {
      name = frame->name;
    }
  }
  return name.size();
}

// The copy dies before the named owner: a reference would do.
size_t copy_assigned_member_within_named_owner_bad(int i) {
  const auto frame = find_frame(i);
  if (frame) {
    std::string name = "unknown";
    name = frame->name;
    return name.size();
  }
  return 0;
}

// Another named owner keeps the frame alive after the inner one dies: a reference would do, and
// so would one instead of the inner owner.
size_t copy_assigned_member_outlives_one_of_two_named_owners_bad(int i) {
  const auto keep = find_frame(i);
  std::string name = "unknown";
  if (keep) {
    const auto frame = keep;
    name = frame->name;
  }
  return name.size();
}

// The copy is last read before the named owner is released: a reference would do there.
size_t copy_assigned_member_last_read_in_scope_bad(int i) {
  std::string name = "unknown";
  size_t n = 0;
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    n = name.size();
  }
  return n;
}

size_t copy_assigned_member_read_in_return_bad(int i) {
  std::string name = "unknown";
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    return name.size();
  }
  return 0;
}

size_t copy_assigned_member_last_read_before_reset_bad(int i) {
  auto frame = find_frame(i);
  std::string name = "unknown";
  if (!frame) {
    return 0;
  }
  name = frame->name;
  size_t n = name.size();
  frame.reset();
  return n;
}

// The copy is read after the owner is released by [reset]: it is needed.
size_t copy_assigned_member_read_after_reset_ok(int i) {
  auto frame = find_frame(i);
  std::string name = "unknown";
  if (!frame) {
    return 0;
  }
  name = frame->name;
  frame.reset();
  return name.size();
}

struct Borrowing {
  std::string* external;
};

// no body: the returned owner may be the only one, or share the object
std::shared_ptr<Borrowing> find_borrowing(int i);

// The source is a string the object only points to, which outlives the owner.
size_t copy_assigned_through_borrowed_pointer_bad(int i) {
  std::string external = "long lived";
  std::string name = "unknown";
  if (const auto b = find_borrowing(i)) {
    b->external = &external;
    name = *b->external;
  }
  return name.size();
}

// The release on one path must not count against a read on another: on every path below the copy
// is read only while the owner still holds the object, so a reference would do.

size_t copy_assigned_member_reset_on_other_path_bad(int i, bool c) {
  auto frame = find_frame(i);
  if (!frame) {
    return 0;
  }
  std::string name = "unknown";
  name = frame->name;
  if (c) {
    frame.reset();
    return 0;
  }
  return name.size();
}

size_t copy_assigned_member_reset_on_other_path_then_work_bad(int i, bool c) {
  auto frame = find_frame(i);
  if (!frame) {
    return 0;
  }
  std::string name = "unknown";
  name = frame->name;
  if (c) {
    frame.reset();
    return 0;
  }
  int extra = frame->count;
  return name.size() + extra;
}

size_t copy_member_reset_on_other_path_bad(int i, bool c) {
  auto frame = find_frame(i);
  if (!frame) {
    return 0;
  }
  const std::string name = frame->name;
  if (c) {
    frame.reset();
    return 0;
  }
  int extra = frame->count;
  return name.size() + extra;
}

size_t copy_assigned_member_early_return_in_scope_bad(int i, bool c) {
  std::string name = "unknown";
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    if (c) {
      return 0;
    }
    int extra = frame->count;
    return name.size() + extra;
  }
  return 0;
}

// same, with a longer early-return path
size_t copy_assigned_member_long_early_return_in_scope_bad(int i, bool c) {
  std::string name = "unknown";
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    if (c) {
      size_t k = frame->count + 1;
      k = k * 2 + frame->count;
      k = k * 3 + frame->count;
      k = k * 5 + frame->count;
      return k;
    }
    int extra = frame->count;
    return name.size() + extra;
  }
  return 0;
}

size_t copy_assigned_member_short_branch_before_read_bad(int i, bool c) {
  std::string name = "unknown";
  size_t n = 0;
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    if (c) {
      n = frame->count + 1;
    }
    n += name.size();
  }
  return n;
}

size_t copy_assigned_member_long_branch_before_read_bad(int i, bool c) {
  std::string name = "unknown";
  size_t n = 0;
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    if (c) {
      n = frame->count + 1;
      n = n * 2 + frame->count;
      n = n * 3 + frame->count;
    }
    n += name.size();
  }
  return n;
}

size_t copy_assigned_member_reset_branch_then_join_bad(int i, bool c) {
  auto frame = find_frame(i);
  if (!frame) {
    return 0;
  }
  std::string name = "unknown";
  name = frame->name;
  size_t n = 0;
  if (c) {
    n = name.size();
  } else {
    frame.reset();
  }
  return n;
}

// same, with a longer reset branch
size_t copy_assigned_member_long_reset_branch_then_join_bad(int i, bool c) {
  auto frame = find_frame(i);
  if (!frame) {
    return 0;
  }
  std::string name = "unknown";
  name = frame->name;
  size_t n = 0;
  if (c) {
    n = name.size();
  } else {
    n = frame->count + 1;
    n = n * 2 + frame->count;
    n = n * 3 + frame->count;
    frame.reset();
  }
  return n;
}

// Discarding the value after the release reads nothing.
size_t copy_assigned_member_discarded_after_scope_bad(int i) {
  std::string name = "unknown";
  size_t n = 0;
  if (const auto frame = find_frame(i)) {
    name = frame->name;
    n = name.size();
  }
  (void)name;
  static_cast<void>(name);
  return n;
}

// One copy into the variable read after its owner's release keeps every copy into that variable
// unreported, as a modified copy does: the copy on the else path is read only in its owner's
// scope, so a reference would do there.
size_t FN_copy_assigned_member_read_in_scope_on_one_path_bad(int i, bool c) {
  std::string name = "unknown";
  size_t n = 0;
  if (c) {
    if (const auto first = find_frame(i)) {
      name = first->name;
    }
    n = name.size();
  } else {
    if (const auto second = find_frame(i + 1)) {
      name = second->name;
      n = name.size();
    }
  }
  return n;
}

// Only reads of the variable itself count: a read through a reference bound to it, or of one of
// its fields, after the release is not seen, so these needed copies are still reported.
size_t FP_copy_assigned_member_read_through_alias_after_scope_ok(int i) {
  std::string name = "unknown";
  const std::string& alias = name;
  if (const auto frame = find_frame(i)) {
    name = frame->name;
  }
  return alias.size();
}

struct Labelled {
  int a;
  std::string label;
};

struct LabelledHolder {
  Labelled labelled;
};

// no body: the returned owner may be the only one, or share the object
std::shared_ptr<LabelledHolder> find_labelled(int i);

int FP_copy_assigned_object_field_read_after_scope_ok(int i) {
  Labelled copy{};
  if (const auto holder = find_labelled(i)) {
    copy = holder->labelled;
  }
  return copy.a;
}

// A named owner from shared_from_this() owns `this`, which the caller keeps alive for the whole
// call: releasing it does not end the object's lifetime, so a copy of a member read afterwards
// could still be a reference.
struct Session : std::enable_shared_from_this<Session> {
  Frame current;

  size_t copy_member_read_after_self_reset_bad() {
    auto self = shared_from_this();
    const auto data = self->current.data;
    self.reset();
    return data.size();
  }

  // An owner of another object may end its lifetime when released: the copy is needed.
  size_t copy_assigned_member_read_after_found_frame_reset_ok(int i) {
    auto frame = find_frame(i);
    std::string name = "unknown";
    if (!frame) {
      return 0;
    }
    name = frame->name;
    frame.reset();
    return name.size();
  }
};

} // namespace unnecessary_copy_temporary_owner
