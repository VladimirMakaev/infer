/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

// The constructors of a standard library payload are often not in the capture.
// Their models must still build the payload, or it is left with unknown
// contents and a non-empty vector reads as possibly empty.
namespace optional_std_payload {

struct Snapshot {
  int round;
  int lives;
};

using Frames = std::optional<std::vector<Snapshot>>;

const Snapshot* last_snapshot(const Frames& frames) {
  if (!frames.has_value() || frames->empty()) {
    return nullptr;
  }
  return &frames->back();
}

int round_of(const Frames& frames) { return last_snapshot(frames)->round; }

std::vector<Snapshot> one_frame() {
  std::vector<Snapshot> frames;
  frames.push_back({3, 5});
  return frames;
}

int assign_filled_vector_ok() {
  std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames = v;
  return round_of(frames) + v.back().lives;
}

int assign_moved_vector_ok() {
  std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames = std::move(v);
  return round_of(frames);
}

int construct_from_filled_vector_ok() {
  Frames frames(one_frame());
  return round_of(frames);
}

int in_place_from_filled_vector_ok() {
  std::vector<Snapshot> v = one_frame();
  Frames frames(std::in_place, v);
  return round_of(frames) + v.back().lives;
}

int emplace_filled_vector_ok() {
  std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames.emplace(v);
  return round_of(frames) + v.back().lives;
}

struct Client {
  void set(const std::vector<Snapshot>& frames) { match = frames; }
  int round() const { return snapshot()->round; }
  bool lean_cleared() const { return round() == 3 && snapshot()->lives > 0; }
  const Snapshot* snapshot() const { return last_snapshot(match); }
  Frames match;
};

bool member_through_helpers_ok() {
  std::vector<Snapshot> v = one_frame();
  Client client;
  client.match = v;
  return client.lean_cleared();
}

// The setter cannot tell whether the optional is engaged, and over an engaged
// optional the payload would be assigned, not constructed.
bool FP_member_set_through_helpers_ok() {
  std::vector<Snapshot> v = one_frame();
  Client client;
  client.set(v);
  return client.lean_cleared();
}

// the source of a move is left empty
int moved_from_vector_is_empty_bad() {
  std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames = std::move(v);
  if (v.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return round_of(frames);
}

// a const rvalue is copied
int move_from_const_vector_copies_ok() {
  const std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames = std::move(v);
  if (v.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return round_of(frames);
}

int assign_filled_string_ok() {
  std::string s("abc");
  std::optional<std::string> o;
  o = s;
  if (o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return s.size();
}

int copy_is_independent_of_source_ok() {
  std::string s("abc");
  std::optional<std::string> o;
  o = s;
  s.clear();
  if (o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// The literal reaches the payload's constructor as a reference to a char
// array, which no std::string model takes, so the payload is not constructed.
int FP_construct_string_from_literal_ok() {
  std::optional<std::string> o("abc");
  if (o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_filled_vector_ok() {
  std::vector<Snapshot> v = one_frame();
  auto p = std::make_shared<std::vector<Snapshot>>(v);
  if (p->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return v.back().lives;
}

// the models keep the empty payloads empty
int assign_empty_vector_bad() {
  std::vector<Snapshot> v;
  Frames frames;
  frames = v;
  return round_of(frames) + v.size();
}

int construct_from_empty_vector_bad() {
  Frames frames(std::vector<Snapshot>{});
  return round_of(frames);
}

int emplace_then_clear_bad() {
  std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames.emplace(v);
  frames->clear();
  return round_of(frames) + v.back().lives;
}

int assign_empty_string_bad() {
  std::string s;
  std::optional<std::string> o;
  o = s;
  if (o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return s.size();
}

int copy_null_shared_ptr_bad() {
  std::shared_ptr<int> s;
  std::optional<std::shared_ptr<int>> o;
  o = s;
  return **o;
}

int make_shared_empty_vector_bad() {
  auto p = std::make_shared<std::vector<Snapshot>>();
  if (p->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int no_payload_bad() {
  Frames frames;
  return frames->size();
}

// Only default, copy and move construction use the models: other overloads
// keep the approximation, and with it these findings.

// the range constructor builds one element
int emplace_pointer_range_bad() {
  std::vector<int> one;
  std::optional<std::vector<std::vector<int>>> o;
  o.emplace(&one, &one + 1);
  if (!o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// the outer pointer owns a non-null pointer to an empty inner one
int emplace_owning_raw_pointer_bad() {
  std::optional<std::shared_ptr<std::shared_ptr<int>>> o;
  o.emplace(new std::shared_ptr<int>());
  if (*o) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// The raw pointer's new owner is not modelled here, so it reads as leaked.
int FP_emplace_owning_raw_pointer_ok() {
  std::optional<std::shared_ptr<std::shared_ptr<int>>> o;
  o.emplace(new std::shared_ptr<int>());
  return (*o)->use_count();
}

struct EmptyView : std::string {
  EmptyView() : std::string("abc") {}
  operator std::string_view() const { return {}; }
};

// std::string is built from the empty view, not copied from the base class
int emplace_string_from_derived_bad() {
  EmptyView source;
  std::optional<std::string> o;
  o.emplace(source);
  if (o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A moved-from string is empty, but the move model of std::string keeps its
// length: the models of std::optional use it only for a captured constructor.
int FN_assign_moved_string_either_empty_bad() {
  std::string source("abc");
  std::optional<std::string> dest;
  dest = std::move(source);
  if (dest->empty() || source.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a const rvalue string is copied
int assign_const_moved_string_ok() {
  const std::string source("abc");
  std::optional<std::string> dest;
  dest = std::move(source);
  if (dest->empty() || source.empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a copy of a vector of trivially copyable elements keeps their number
int copied_vector_is_not_empty_bad() {
  std::vector<Snapshot> v = one_frame();
  Frames frames;
  frames = v;
  if (!frames->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return v.back().lives;
}

// A shared_ptr payload counts its owners, and moving or assigning an optional
// moves or assigns it: no constructor model stands for these.
using Shared = std::optional<std::shared_ptr<int>>;

// the moved-from payload is empty
int optional_move_count_bad() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  Shared dest(std::move(source));
  if (source->use_count() != 2) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_move_assign_count_bad() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  Shared dest;
  dest = std::move(source);
  if (source->use_count() != 2) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_move_count_ok() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  Shared dest(std::move(source));
  if (source->use_count() == 2) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a moved-from optional stays engaged
int optional_move_keeps_engaged_bad() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  Shared dest(std::move(source));
  if (source.has_value()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// two owners, not three
int repeated_copy_assign_count_bad() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  Shared dest;
  dest = source;
  int first = **dest;
  dest = source;
  if (source->use_count() != 3) {
    return *static_cast<int*>(nullptr);
  }
  int second = **dest;
  dest->reset();
  return first + second;
}

int repeated_copy_assign_count_ok() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  Shared dest;
  dest = source;
  int first = **dest;
  dest = source;
  if (source->use_count() == 3) {
    return *static_cast<int*>(nullptr);
  }
  int second = **dest;
  dest->reset();
  return first + second;
}

// the assignment releases the former owner
int copy_assign_releases_old_owner_bad() {
  Shared old_owner;
  old_owner.emplace();
  old_owner->reset(new int(7));
  Shared new_owner;
  new_owner.emplace();
  new_owner->reset(new int(8));
  Shared dest = old_owner;
  dest = new_owner;
  if (old_owner->use_count() != 2) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int self_copy_count_bad() {
  Shared source;
  source.emplace();
  source->reset(new int(7));
  source = source;
  if (source->use_count() != 2) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace optional_std_payload
