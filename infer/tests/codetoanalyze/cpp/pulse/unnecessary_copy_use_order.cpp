/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <unordered_map>
#include <vector>

// A use of the source makes a copy into a field necessary only if it can run
// after the copy in the same call. Each path records its uses with its own
// timestamps, so the order is taken from the control flow.
namespace unnecessary_copy_use_order {

int unknown();
void use_vector(const std::vector<int>& v);

struct Holder {
  std::vector<int> items;
};

// a longer branch before the copy reaches it later than a shorter one
Holder short_branch_first_bad(bool b) {
  std::vector<int> local;
  if (b) {
    unknown();
  } else {
    unknown();
    unknown();
    unknown();
    unknown();
  }
  Holder h;
  h.items = local;
  return h;
}

// control: the same with the longer branch first
Holder long_branch_first_bad(bool b) {
  std::vector<int> local;
  if (b) {
    unknown();
    unknown();
    unknown();
    unknown();
  } else {
    unknown();
  }
  Holder h;
  h.items = local;
  return h;
}

Holder loop_before_copy_bad(int n) {
  std::vector<int> local;
  for (int i = 0; i < n; i++) {
    unknown();
  }
  Holder h;
  h.items = local;
  return h;
}

struct Item {
  int kind;
};

struct Request {
  std::vector<Item> items;
};

Request filled_in_loop_bad(const std::unordered_map<int, int>& map,
                           unsigned long n) {
  std::vector<Item> items(n);
  int i = 0;
  for (const auto& entry : map) {
    items[i].kind = entry.first + entry.second;
    i++;
  }
  Request request;
  request.items = items;
  return request;
}

// control: no branch at all
Holder no_branch_bad() {
  std::vector<int> local;
  Holder h;
  h.items = local;
  return h;
}

Holder modified_after_copy_ok() {
  std::vector<int> local;
  Holder h;
  h.items = local;
  local.push_back(1);
  return h;
}

Holder read_after_copy_ok(bool b) {
  std::vector<int> local;
  if (b) {
    local.push_back(1);
  }
  Holder h;
  h.items = local;
  use_vector(local);
  return h;
}

// the use shares the copy's location, but it is another call
#define COPY_THEN_USE(dst, src) dst = src, use_vector(src)

Holder use_at_copy_location_ok() {
  std::vector<int> local;
  Holder h;
  COPY_THEN_USE(h.items, local);
  return h;
}

// each iteration copies `local` again, so the next one still reads it
void copy_repeated_in_loop_ok(int n, Holder& h) {
  std::vector<int> local;
  for (int i = 0; i < n; i++) {
    h.items = local;
    unknown();
  }
}

// control: each iteration copies a new `local`, which nothing reads afterwards
Holder fresh_source_copied_in_loop_bad(int n) {
  Holder h;
  for (int i = 0; i < n; i++) {
    std::vector<int> local(i);
    h.items = local;
  }
  return h;
}

struct Session {
  int configure(int pid);
};

struct Outcome {
  std::shared_ptr<Session> session;
  bool configured;
};

std::shared_ptr<Session> make_session(int type);
void consume(const std::shared_ptr<Session>& session);

struct Device {
  std::shared_ptr<Session> active_;

  // the failing branch, written below the copy, cannot run after it
  Outcome other_branch_uses_bad(int type, int pid) {
    std::shared_ptr<Session> session = make_session(type);
    if (session->configure(pid) == 0) {
      return {session, true};
    }
    active_ = nullptr;
    consume(session);
    return {nullptr, false};
  }

  // control: the failing branch written above the copy
  Outcome other_branch_first_bad(int type, int pid) {
    std::shared_ptr<Session> session = make_session(type);
    if (session->configure(pid) != 0) {
      active_ = nullptr;
      consume(session);
      return {nullptr, false};
    }
    return {session, true};
  }

  // both branches copy `session` into the field and then let it die
  Outcome both_branches_copy_bad(int type, int pid) {
    std::shared_ptr<Session> session = make_session(type);
    if (session && session->configure(pid) == 0) {
      active_ = session;
      return {session, true};
    }
    active_ = nullptr;
    return {session, false};
  }

  Outcome reset_after_copy_ok(int type) {
    std::shared_ptr<Session> session = make_session(type);
    Outcome result{session, true};
    session.reset();
    return result;
  }
};

// A move constructor that copies a member on one branch copies: the use of
// the source on the other branch cannot follow that copy.
struct MovesOrCopies {
  std::vector<int> items;
  bool keep;
  MovesOrCopies() = default;
  MovesOrCopies(const MovesOrCopies&) = default;
  MovesOrCopies& operator=(const MovesOrCopies&) = default;
  MovesOrCopies(MovesOrCopies&& o) : keep(o.keep) {
    if (keep) {
      items = o.items;
    } else {
      unknown();
      unknown();
      use_vector(o.items);
    }
  }
  MovesOrCopies& operator=(MovesOrCopies&&) = default;
};

class ConstructedIntoFieldMovesOrCopies_Bad {
  MovesOrCopies field;

 public:
  // reported without a `std::move` autofix: the move constructor copies
  ConstructedIntoFieldMovesOrCopies_Bad(MovesOrCopies a) : field(a) {}
};

} // namespace unnecessary_copy_use_order
