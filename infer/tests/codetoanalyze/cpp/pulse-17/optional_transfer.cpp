/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>
#include <optional>
#include <string>
#include <type_traits>
#include <utility>
#include <vector>

// Declared here rather than included, so that the test needs no boost headers.
namespace boost {
struct none_t {};
extern const none_t none;
template <class T>
class optional {
 public:
  optional();
  optional(const T& value);
  optional& operator=(none_t);
  void reset();
  T& operator*();
  ~optional();
};
} // namespace boost

// Copying or moving an optional constructs its payload from the payload of the
// other optional with the copy or move constructor of the contained type, or
// assigns it with the copy or move assignment over an engaged optional.
namespace optional_transfer {

struct Snapshot {
  int round;
  int lives;
};

struct Match {
  std::vector<Snapshot> frames;
  const Snapshot* last() const {
    return frames.empty() ? nullptr : &frames.back();
  }
};

int round_of(const std::optional<Match>& match) { return match->last()->round; }

int copy_assign_ok() {
  std::optional<Match> source(std::in_place);
  std::optional<Match> match;
  match = source;
  match->frames.push_back({3, 5});
  return round_of(match);
}

int move_assign_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match;
  match = std::move(source);
  return round_of(match);
}

int move_construct_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match(std::move(source));
  return round_of(match);
}

int push_after_move_assign_ok() {
  std::optional<Match> source(std::in_place);
  std::optional<Match> match;
  match = std::move(source);
  match->frames.push_back({3, 5});
  return round_of(match);
}

int move_assign_after_reset_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match(std::in_place);
  match = std::nullopt;
  match = std::move(source);
  return round_of(match);
}

// the payloads are distinct objects after a copy
int copy_assign_then_clear_source_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match;
  match = source;
  source->frames.clear();
  return round_of(match);
}

int copy_construct_then_clear_copy_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match(source);
  match->frames.clear();
  return round_of(source);
}

int copy_assign_then_clear_copy_bad() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match;
  match = source;
  match->frames.clear();
  return round_of(match);
}

int move_assign_empty_payload_bad() {
  std::optional<Match> source(std::in_place);
  std::optional<Match> match;
  match = std::move(source);
  return round_of(match);
}

int copy_construct_empty_payload_bad() {
  std::optional<Match> source(std::in_place);
  std::optional<Match> match(source);
  source->frames.push_back({3, 5});
  return round_of(match);
}

int copy_construct_empty_source_bad() {
  std::optional<Match> source;
  std::optional<Match> match(source);
  return round_of(match);
}

struct Client {
  std::optional<Match> match;
  const Snapshot* last() const { return match ? match->last() : nullptr; }
  int round() const { return last()->round; }
  bool lean_cleared() const { return round() == 3 && last()->lives > 0; }
};

bool member_through_helpers_ok() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  Client client;
  client.match = std::move(match);
  return client.lean_cleared();
}

std::optional<Match> one_frame() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  return match;
}

bool member_from_returned_optional_ok() {
  Client client;
  client.match = one_frame();
  return client.lean_cleared();
}

// the source of a move keeps a moved-from, here empty, vector
int moved_from_source_bad() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match(std::move(source));
  return round_of(source);
}

// over an engaged optional the payload is assigned in place
int move_assign_over_engaged_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match(std::in_place);
  match = std::move(source);
  return round_of(match);
}

// The copy assignment of Match runs, but in its summary the vector's copy
// assignment does not know the capacity of the source and keeps the old size,
// as it does for `Match a, b; b = a;`.
int FP_copy_assign_over_engaged_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match(std::in_place);
  match = source;
  source->frames.clear();
  return round_of(match);
}

void assign(std::optional<Match>& match, const std::optional<Match>& source) {
  match = source;
}

// The callee cannot tell whether the destination is engaged, so whether the
// payload is constructed or assigned: it is left unknown.
int FP_assign_through_helper_ok() {
  std::optional<Match> source(std::in_place);
  source->frames.push_back({3, 5});
  std::optional<Match> match;
  assign(match, source);
  return round_of(match);
}

int move_assign_over_engaged_bad() {
  std::optional<Match> source(std::in_place);
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  match = std::move(source);
  return round_of(match);
}

int self_assign_ok() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  std::optional<Match>& same = match;
  match = same;
  return round_of(match);
}

// The copy counts one more owner, and assigning over it releases that owner.
struct Holder {
  std::shared_ptr<int> owner;
};

int assignment_releases_copied_owner_ok() {
  std::optional<Holder> first(std::in_place);
  first->owner.reset(new int(1));
  std::optional<Holder> second(std::in_place);
  second->owner.reset(new int(2));
  std::optional<Holder> copy(first);
  copy = second;
  if (first->owner.use_count() != 1) {
    return *static_cast<int*>(nullptr);
  }
  return *copy->owner;
}

int assignment_releases_copied_owner_bad() {
  std::optional<Holder> first(std::in_place);
  first->owner.reset(new int(1));
  std::optional<Holder> second(std::in_place);
  second->owner.reset(new int(2));
  std::optional<Holder> copy(first);
  copy = second;
  if (first->owner.use_count() == 1) {
    return *static_cast<int*>(nullptr);
  }
  return *copy->owner;
}

// disengaging an optional destroys its payload, which releases what it owns
int copy_then_reset_ok() {
  std::optional<Holder> first(std::in_place);
  first->owner.reset(new int(1));
  std::optional<Holder> copy(first);
  copy.reset();
  return *first->owner;
}

int copy_then_nullopt_releases_owner_ok() {
  std::optional<Holder> first(std::in_place);
  first->owner.reset(new int(1));
  std::optional<Holder> copy(first);
  copy = std::nullopt;
  if (first->owner.use_count() != 1) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int copy_then_assign_empty_ok() {
  std::optional<Holder> first(std::in_place);
  first->owner.reset(new int(1));
  std::optional<Holder> copy(first);
  std::optional<Holder> empty;
  copy = empty;
  return *first->owner;
}

// a self-assignment leaves the owner as it was, and the path goes on, also in a
// caller passing one optional twice
int self_assign_keeps_owner_ok() {
  std::optional<Holder> object(std::in_place);
  object->owner.reset(new int(1));
  std::optional<Holder>& same = object;
  object = same;
  if (object->owner.use_count() != 1) {
    return *static_cast<int*>(nullptr);
  }
  return *object->owner;
}

int self_assign_owner_then_bug_bad() {
  std::optional<Holder> object(std::in_place);
  object->owner.reset(new int(1));
  std::optional<Holder>& same = object;
  object = same;
  return *static_cast<int*>(nullptr);
}

void assign_engaged(std::optional<Holder>& dest,
                    const std::optional<Holder>& source) {
  if (dest && source) {
    dest = source;
  }
}

int helper_self_assign_then_bug_bad() {
  std::optional<Holder> object(std::in_place);
  object->owner.reset(new int(1));
  assign_engaged(object, object);
  return *static_cast<int*>(nullptr);
}

// a self-assignment keeps iterators and pointers into the payload valid
int self_assign_keeps_iterator_ok() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  auto it = match->frames.begin();
  const std::optional<Match>& same = match;
  match = same;
  return it->round;
}

int self_assign_vector_keeps_iterator_ok() {
  std::optional<std::vector<int>> object(std::in_place);
  object->push_back(1);
  auto it = object->begin();
  const auto& same = object;
  object = same;
  return *it;
}

void assign_engaged_match(std::optional<Match>& dest,
                          const std::optional<Match>& source) {
  if (dest && source) {
    dest = source;
  }
}

int helper_self_assign_keeps_iterator_ok() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  auto it = match->frames.begin();
  assign_engaged_match(match, match);
  return it->round;
}

int helper_assign_invalidates_dest_iterator_bad() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({1, 1});
  auto it = match->frames.begin();
  std::optional<Match> other(std::in_place);
  other->frames.push_back({3, 5});
  assign_engaged_match(match, other);
  return it->round;
}

void assign_engaged_vector(std::optional<std::vector<int>>& dest,
                           const std::optional<std::vector<int>>& source) {
  if (dest && source) {
    dest = source;
  }
}

int helper_self_assign_vector_keeps_iterator_ok() {
  std::optional<std::vector<int>> object(std::in_place);
  object->push_back(1);
  auto it = object->begin();
  assign_engaged_vector(object, object);
  return *it;
}

struct Named {
  std::string name;
};

char self_assign_keeps_string_data_ok() {
  std::optional<Named> object(std::in_place);
  object->name = "abc";
  const char* data = object->name.c_str();
  const auto& same = object;
  object = same;
  return data[0];
}

// assigning another payload may invalidate iterators into the destination
int assign_invalidates_dest_iterator_bad() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({1, 1});
  auto it = match->frames.begin();
  std::optional<Match> other(std::in_place);
  other->frames.push_back({3, 5});
  match = other;
  return it->round;
}

// An implicit assignment runs the assignments of the subobjects, which may
// change them even when an object is assigned to itself.
struct Repair {
  int value = 42;
  int* ptr = nullptr;
  Repair& operator=(const Repair&) {
    ptr = &value;
    return *this;
  }
};

struct ImplicitCopy {
  Repair member;
};

int nested_self_copy_repairs_ok() {
  std::optional<ImplicitCopy> object(std::in_place);
  const auto& same = object;
  object = same;
  return *object->member.ptr;
}

int nested_without_copy_bad() {
  std::optional<ImplicitCopy> object(std::in_place);
  return *object->member.ptr;
}

struct MoveReset {
  int value = 42;
  int* ptr = &value;
  MoveReset() = default;
  MoveReset(MoveReset&&) = default;
  MoveReset& operator=(MoveReset&& other) {
    if (this == &other) {
      ptr = nullptr;
    }
    return *this;
  }
};

struct ImplicitMove {
  MoveReset member;
};

int nested_self_move_resets_bad() {
  std::optional<ImplicitMove> object(std::in_place);
  auto& same = object;
  object = std::move(same);
  return *object->member.ptr;
}

int nested_move_keeps_ok() {
  std::optional<ImplicitMove> object(std::in_place);
  std::optional<ImplicitMove> other(std::in_place);
  object = std::move(other);
  return *object->member.ptr;
}

struct Owner {
  std::unique_ptr<int> owned;
};

int move_then_nullopt_ok() {
  std::optional<Owner> source(std::in_place);
  source->owned.reset(new int(1));
  std::optional<Owner> owner(std::move(source));
  owner = std::nullopt;
  return 0;
}

int payload_used_after_reset_bad() {
  std::optional<Match> match(std::in_place);
  match->frames.push_back({3, 5});
  const Match& payload = *match;
  match.reset();
  return payload.frames.size();
}

// A move runs the members taking a non-const rvalue reference, whatever order
// they are declared in, and a const payload the members taking a const one.
struct MoveFirst {
  int* ptr;
  explicit MoveFirst(int* p) : ptr(p) {}
  MoveFirst(MoveFirst&&) : ptr(nullptr) {}
  MoveFirst(const MoveFirst&& source) : ptr(source.ptr) {}
  MoveFirst& operator=(MoveFirst&&) {
    ptr = nullptr;
    return *this;
  }
  MoveFirst& operator=(const MoveFirst&& source) {
    ptr = source.ptr;
    return *this;
  }
};

struct ConstMoveFirst {
  int* ptr;
  explicit ConstMoveFirst(int* p) : ptr(p) {}
  ConstMoveFirst(const ConstMoveFirst&& source) : ptr(source.ptr) {}
  ConstMoveFirst(ConstMoveFirst&&) : ptr(nullptr) {}
  ConstMoveFirst& operator=(const ConstMoveFirst&& source) {
    ptr = source.ptr;
    return *this;
  }
  ConstMoveFirst& operator=(ConstMoveFirst&&) {
    ptr = nullptr;
    return *this;
  }
};

int move_construct_runs_move_bad() {
  int n = 1;
  std::optional<MoveFirst> source(std::in_place, &n);
  std::optional<MoveFirst> dest(std::move(source));
  return *dest->ptr;
}

int move_construct_declared_after_const_bad() {
  int n = 1;
  std::optional<ConstMoveFirst> source(std::in_place, &n);
  std::optional<ConstMoveFirst> dest(std::move(source));
  return *dest->ptr;
}

// A member declared by the program may be ref-qualified, which the capture does
// not record, so which of these assignments runs on the payload is not proven:
// the payload is unknown.
int FN_move_assign_declared_after_const_bad() {
  int n = 1;
  std::optional<ConstMoveFirst> source(std::in_place, &n), dest(std::in_place, &n);
  dest = std::move(source);
  return *dest->ptr;
}

struct RefQualifiedAssign {
  int* ptr;
  explicit RefQualifiedAssign(int* p) : ptr(p) {}
  RefQualifiedAssign(const RefQualifiedAssign&) = default;
  RefQualifiedAssign(RefQualifiedAssign&&) = default;
  RefQualifiedAssign& operator=(RefQualifiedAssign&&) && {
    ptr = nullptr;
    return *this;
  }
  RefQualifiedAssign& operator=(const RefQualifiedAssign& other) & {
    ptr = other.ptr;
    return *this;
  }
};

int ref_qualified_assignment_ok() {
  int n = 1;
  std::optional<RefQualifiedAssign> source(std::in_place, &n);
  std::optional<RefQualifiedAssign> dest(std::in_place, &n);
  dest = std::move(source);
  return *dest->ptr;
}

// The capture does not list the specializations of member templates either, one
// of which runs when the only member listed is rvalue-qualified: no assignment
// declared by the program is proven to run on the payload.
struct RvalueOnlyCopy {
  int value = 42;
  int* ptr = &value;
  RvalueOnlyCopy& operator=(const RvalueOnlyCopy&) && {
    ptr = nullptr;
    return *this;
  }
  template <class U>
  RvalueOnlyCopy& operator=(U&&) & {
    return *this;
  }
};

int lvalue_assignment_runs_template_ok() {
  const std::optional<RvalueOnlyCopy> source(std::in_place);
  std::optional<RvalueOnlyCopy> dest(std::in_place);
  dest = source;
  return *dest->ptr;
}

// An assignment that is not proven to run leaves the payload unknown, and what
// it owned may have been released by the assignment that ran.
struct OwningPayload {
  int* ptr;
  explicit OwningPayload(int* p) : ptr(p) {}
  OwningPayload(OwningPayload&& other) : ptr(other.ptr) { other.ptr = nullptr; }
  OwningPayload(const OwningPayload& other) : ptr(new int(*other.ptr)) {}
  OwningPayload& operator=(const OwningPayload& other) {
    if (this != &other) {
      delete ptr;
      ptr = new int(*other.ptr);
    }
    return *this;
  }
  OwningPayload& operator=(OwningPayload&& other) {
    if (this != &other) {
      delete ptr;
      ptr = other.ptr;
      other.ptr = nullptr;
    }
    return *this;
  }
  ~OwningPayload() { delete ptr; }
};

int two_moves_owning_ok() {
  std::optional<OwningPayload> object;
  std::optional<OwningPayload> first(std::in_place, new int(1));
  object = std::move(first);
  std::optional<OwningPayload> second(std::in_place, new int(2));
  object = std::move(second);
  return *object->ptr;
}

struct MoveOnlyPayload {
  int* ptr;
  explicit MoveOnlyPayload(int* p) : ptr(p) {}
  MoveOnlyPayload(MoveOnlyPayload&& other) : ptr(other.ptr) { other.ptr = nullptr; }
  MoveOnlyPayload& operator=(MoveOnlyPayload&& other) {
    if (this != &other) {
      delete ptr;
      ptr = other.ptr;
      other.ptr = nullptr;
    }
    return *this;
  }
  ~MoveOnlyPayload() { delete ptr; }
};

int two_moves_move_only_ok() {
  std::optional<MoveOnlyPayload> object;
  std::optional<MoveOnlyPayload> first(std::in_place, new int(1));
  object = std::move(first);
  std::optional<MoveOnlyPayload> second(std::in_place, new int(2));
  object = std::move(second);
  return *object->ptr;
}

// the implicit assignment of the payload runs that of its member, which does not
// release what the member owned
struct LeakingMove {
  int* ptr;
  explicit LeakingMove(int* p) : ptr(p) {}
  LeakingMove(LeakingMove&& other) : ptr(other.ptr) { other.ptr = nullptr; }
  LeakingMove& operator=(LeakingMove&& other) {
    ptr = other.ptr;
    other.ptr = nullptr;
    return *this;
  }
  ~LeakingMove() { delete ptr; }
};

struct LeakingHolder {
  LeakingMove member;
  explicit LeakingHolder(int* p) : member(p) {}
};

int move_assign_leaks_old_member_bad() {
  std::optional<LeakingHolder> object(std::in_place, new int(1));
  std::optional<LeakingHolder> other(std::in_place, new int(2));
  object = std::move(other);
  return *object->member.ptr;
}

// A value assigned over a payload that a copy or a move made replaces it: the
// assignment that runs may release what it owned.
int copy_then_assign_value_ok() {
  std::optional<OwningPayload> source(std::in_place, new int(1));
  std::optional<OwningPayload> object(source);
  object = OwningPayload(new int(2));
  return *object->ptr;
}

int move_then_assign_lvalue_ok() {
  std::optional<OwningPayload> source(std::in_place, new int(1));
  std::optional<OwningPayload> object(std::move(source));
  OwningPayload value(new int(2));
  object = value;
  return *object->ptr;
}

// the new payload does not release what it owns
struct RawOwner {
  int* ptr;
};

int assign_value_leaks_new_payload_bad() {
  int n = 1;
  std::optional<RawOwner> object(RawOwner{&n});
  object = RawOwner{new int(2)};
  return *object->ptr;
}

// A constructor with more parameters may have default arguments: the move
// constructor below is not proven to be the one that runs, so the payload is
// unknown, and no other constructor stands for it.
struct DefaultedMove {
  int* ptr;
  explicit DefaultedMove(int* p) : ptr(p) {}
  DefaultedMove(DefaultedMove&& other, int = 0) : ptr(other.ptr) {}
  DefaultedMove(const DefaultedMove&) : ptr(nullptr) { std::abort(); }
};

int defaulted_move_ok() {
  int n = 1;
  std::optional<DefaultedMove> source(std::in_place, &n);
  std::optional<DefaultedMove> dest(std::move(source));
  return *dest->ptr;
}

int defaulted_move_still_reaches_bug_bad() {
  int n = 1;
  std::optional<DefaultedMove> source(std::in_place, &n);
  std::optional<DefaultedMove> dest(std::move(source));
  return *static_cast<int*>(nullptr);
}

int move_const_payload_ok() {
  int n = 1;
  std::optional<const MoveFirst> source(std::in_place, &n);
  std::optional<const MoveFirst> dest(std::move(source));
  return *dest->ptr;
}

// Without a move constructor, a move runs the copy constructor taking a const
// reference. The capture does not list the specializations of member
// templates, one of which could bind the rvalue better, as for GreedyMove
// below, so only a member binding the source with the same reference kind and
// qualifiers is proven to run: here the payload is unknown.
// Revisit when the capture lists the member templates of a class.
struct CopyOnly {
  int* ptr;
  explicit CopyOnly(int* p) : ptr(p) {}
  CopyOnly(const CopyOnly&) : ptr(nullptr) {}
  CopyOnly(CopyOnly& source) : ptr(source.ptr) {}
};

int FN_move_runs_const_copy_bad() {
  int n = 1;
  std::optional<CopyOnly> source(std::in_place, &n);
  std::optional<CopyOnly> dest(std::move(source));
  return *dest->ptr;
}

template <class U, class T>
using same_t = std::enable_if_t<std::is_same_v<std::decay_t<U>, T>, int>;

// a move runs the member templates, not the members taking a const reference
struct GreedyMove {
  int* ptr;
  explicit GreedyMove(int* p) : ptr(p) {}
  GreedyMove(const GreedyMove&) : ptr(nullptr) {}
  template <class U, same_t<U, GreedyMove> = 0>
  GreedyMove(U&& source) : ptr(source.ptr) {}
  GreedyMove& operator=(const GreedyMove&) {
    ptr = nullptr;
    return *this;
  }
  template <class U, same_t<U, GreedyMove> = 0>
  GreedyMove& operator=(U&& source) {
    ptr = source.ptr;
    return *this;
  }
};

int greedy_move_construct_ok() {
  int n = 1;
  std::optional<GreedyMove> source(std::in_place, &n);
  std::optional<GreedyMove> dest(std::move(source));
  return *dest->ptr;
}

int greedy_move_assign_ok() {
  int n = 1, m = 2;
  std::optional<GreedyMove> source(std::in_place, &n);
  std::optional<GreedyMove> dest(std::in_place, &m);
  dest = std::move(source);
  return *dest->ptr;
}

// A self-assignment runs the member, which may change the payload, but no
// assignment declared by the program is proven to run on it (see
// RvalueOnlyCopy): the payload is unknown.
// Revisit when the capture records ref-qualifiers and member templates.
struct Clearing {
  int* ptr;
  explicit Clearing(int* p) : ptr(p) {}
  Clearing(const Clearing&) = default;
  Clearing(Clearing&&) = default;
  Clearing& operator=(const Clearing&) {
    ptr = nullptr;
    return *this;
  }
  Clearing& operator=(Clearing&&) {
    ptr = nullptr;
    return *this;
  }
};

int FN_self_copy_assign_runs_member_bad() {
  int n = 1;
  std::optional<Clearing> object(std::in_place, &n);
  const std::optional<Clearing>& same = object;
  object = same;
  return *object->ptr;
}

// even when the move assignment is the only one not deleted
struct ClearingMove {
  int* ptr;
  explicit ClearingMove(int* p) : ptr(p) {}
  ClearingMove(ClearingMove&&) = default;
  ClearingMove& operator=(ClearingMove&&) {
    ptr = nullptr;
    return *this;
  }
};

int FN_self_move_assign_runs_member_bad() {
  int n = 1;
  std::optional<ClearingMove> object(std::in_place, &n);
  std::optional<ClearingMove>& same = object;
  object = std::move(same);
  return *object->ptr;
}

int FN_nested_self_bad() {
  int n = 1;
  std::optional<std::optional<Clearing>> object(std::in_place);
  object->emplace(&n);
  const auto& same = object;
  object = same;
  return *(*object)->ptr;
}

// When the contained type can be made from the other optional as a whole, the
// forwarding constructor makes the payload from it, engaged or not.
struct Source {
  int* ptr;
  explicit Source(int* p) : ptr(p) {}
};

struct FromOptional {
  int* ptr;
  explicit FromOptional(Source&& source) : ptr(source.ptr) {}
  explicit FromOptional(std::optional<Source>&&) : ptr(nullptr) {}
};

int whole_engaged_optional_bad() {
  int n = 1;
  std::optional<Source> source(std::in_place, &n);
  std::optional<FromOptional> dest(std::move(source));
  return *dest->ptr;
}

int whole_empty_optional_bad() {
  std::optional<Source> source;
  std::optional<FromOptional> dest(std::move(source));
  return *dest->ptr;
}

int whole_empty_optional_engages_ok() {
  std::optional<Source> source;
  std::optional<FromOptional> dest(std::move(source));
  int n = 1;
  int* p = dest.has_value() ? &n : nullptr;
  return *p;
}

// The forwarding assignment assigns the whole optional over an engaged payload,
// but is not proven to run (see RvalueOnlyCopy), and the forwarding constructor
// makes the payload from it in an empty optional.
struct KeepsOnAssign {
  int* ptr;
  explicit KeepsOnAssign(int* p) : ptr(p) {}
  explicit KeepsOnAssign(std::optional<Source>&&) : ptr(nullptr) {}
  explicit KeepsOnAssign(Source&& source) : ptr(source.ptr) {}
  KeepsOnAssign& operator=(std::optional<Source>&&) { return *this; }
  KeepsOnAssign& operator=(Source&&) {
    ptr = nullptr;
    return *this;
  }
};

struct ClearsOnAssign {
  int* ptr;
  explicit ClearsOnAssign(int* p) : ptr(p) {}
  explicit ClearsOnAssign(std::optional<Source>&& source) : ptr(source->ptr) {}
  explicit ClearsOnAssign(Source&& source) : ptr(source.ptr) {}
  ClearsOnAssign& operator=(std::optional<Source>&&) {
    ptr = nullptr;
    return *this;
  }
  ClearsOnAssign& operator=(Source&&) { return *this; }
};

int forwarding_assignment_ok() {
  int n = 1;
  std::optional<Source> source;
  std::optional<KeepsOnAssign> dest(std::in_place, &n);
  dest = std::move(source);
  return *dest->ptr;
}

int FN_forwarding_assignment_lost_bad() {
  int n = 1;
  std::optional<Source> source(std::in_place, &n);
  std::optional<ClearsOnAssign> dest(std::in_place, &n);
  dest = std::move(source);
  return *dest->ptr;
}

int forwarding_assignment_into_empty_bad() {
  int n = 1;
  std::optional<Source> source(std::in_place, &n);
  std::optional<KeepsOnAssign> dest;
  dest = std::move(source);
  return *dest->ptr;
}

// a payload made again after a reset lives in the storage of the destroyed one
struct Tracked {
  int value;
  explicit Tracked(int n) : value(n) {}
  ~Tracked() {}
};

int emplace_after_reset_ok() {
  std::optional<Tracked> object(std::in_place, 1);
  Tracked* p = &*object;
  object.reset();
  object.emplace(2);
  return p->value;
}

int emplace_after_nullopt_ok() {
  std::optional<Tracked> object(std::in_place, 1);
  Tracked* p = &*object;
  object = std::nullopt;
  object.emplace(2);
  return p->value;
}

int assign_after_reset_ok() {
  std::optional<Tracked> object(std::in_place, 1);
  Tracked* p = &*object;
  object.reset();
  object = Tracked(2);
  return p->value;
}

int used_after_reset_bad() {
  std::optional<Tracked> object(std::in_place, 1);
  Tracked* p = &*object;
  object.reset();
  return p->value;
}

// emplace below leaves out a default argument, so the model does not construct
// the payload: it is unknown, in the same storage as the destroyed one
struct Owning {
  int* ptr;
  Owning(int* p, int = 0) : ptr(p) {}
  ~Owning() { delete ptr; }
};

int unresolved_emplace_uses_new_owner_ok() {
  std::optional<Owning> object(std::in_place, new int(1), 0);
  Owning* p = &*object;
  object.reset();
  int n = 2;
  object.emplace(&n);
  object->ptr = new int(2);
  return *p->ptr;
}

int unresolved_emplace_shares_storage_bad() {
  int n = 1;
  std::optional<Owning> object(std::in_place, new int(1), 0);
  Owning* p = &*object;
  object.reset();
  object.emplace(&n);
  object->ptr = nullptr;
  return *p->ptr;
}

// an optional of a reference does not own the object it refers to
int boost_reference_reset_ok() {
  int n = 42;
  boost::optional<int&> object(n);
  int* p = &*object;
  object.reset();
  return *p;
}

int boost_reference_assign_none_ok() {
  int n = 42;
  boost::optional<int&> object(n);
  int* p = &*object;
  object = boost::none;
  return *p;
}

int boost_owned_reset_bad() {
  boost::optional<Tracked> object(Tracked(1));
  Tracked* p = &*object;
  object.reset();
  return p->value;
}

} // namespace optional_transfer
