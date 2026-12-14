/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <utility>

// Each path that reaches a copy makes the copy, and reads the source to do so. Paths are timed
// separately, so the read made on a longer path must not count as a use of the source after the
// copy made on a shorter one: whether the copy is reported must not depend on which path is the
// longest.

namespace copy_path_order {

struct Ctx {
  virtual ~Ctx();
  virtual int resolve(int id, std::shared_ptr<Ctx>& dep) = 0;
  virtual bool usable() const = 0;
};

using CtxPtr = std::shared_ptr<Ctx>;

int consume(CtxPtr c);

// modifies its copy only when r != 0
int move_on_if_failed(int r, CtxPtr c) {
  if (r == 0) {
    return 0;
  }
  return consume(std::move(c));
}

// modifies its copy only when r == 0
int move_on_if_ok(int r, CtxPtr c) {
  if (r != 0) {
    return 0;
  }
  return consume(std::move(c));
}

// Three paths reach the copy, which is modified on the shortest one only. The source is never read
// afterwards, so it can be moved from whichever path is taken.
int copy_modified_on_first_path_bad(int id, CtxPtr parent) {
  if (!parent) {
    return 0;
  }
  CtxPtr dep;
  int r = parent->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    return move_on_if_failed(r, parent);
  }
  return 1;
}

// the same copy, modified on the two longer paths
int copy_modified_on_later_paths_bad(int id, CtxPtr parent) {
  if (!parent) {
    return 0;
  }
  CtxPtr dep;
  int r = parent->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    return move_on_if_ok(r, parent);
  }
  return 1;
}

// the same copy, reached by one path
int copy_on_one_path_bad(int id, CtxPtr parent) {
  if (!parent) {
    return 0;
  }
  CtxPtr dep;
  int r = parent->resolve(id, dep);
  if (r != 0) {
    return move_on_if_failed(r, parent);
  }
  return 1;
}

// the source is read again after the copy, on the same path, so it cannot be moved from
int source_read_after_copy_ok(int id, CtxPtr parent) {
  if (!parent) {
    return 0;
  }
  CtxPtr dep;
  int r = parent->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    int res = move_on_if_failed(r, parent);
    const CtxPtr& again = parent;
    return again->usable() ? res : -res;
  }
  return 1;
}

// The macro names its argument twice, so the second read of the source is at the same location as
// the read the copy makes. It is still a use of the source after the copy.
#define MOVE_ON_THEN_ALIAS(res, p, alias) \
  int res = move_on_if_failed(r, p);      \
  const CtxPtr& alias = p

int macro_argument_named_twice_ok(int id, CtxPtr parent) {
  if (!parent) {
    return 0;
  }
  CtxPtr dep;
  int r = parent->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    MOVE_ON_THEN_ALIAS(res, parent, again);
    return again->usable() ? res : -res;
  }
  return 1;
}

struct Box {
  CtxPtr ptr;
  int n;
};

struct Holder {
  CtxPtr held;
};

int take(CtxPtr c);

// three paths reach a copy into a field, and the source is never read afterwards
int field_copy_on_three_paths_bad(int id, Box box, Holder& holder) {
  if (!box.ptr) {
    return 0;
  }
  CtxPtr dep;
  int r = box.ptr->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    holder.held = box.ptr;
    return 2;
  }
  return 1;
}

// the same copy into a field, reached by one path
int field_copy_on_one_path_bad(int id, Box box, Holder& holder) {
  if (!box.ptr) {
    return 0;
  }
  CtxPtr dep;
  int r = box.ptr->resolve(id, dep);
  if (r != 0) {
    holder.held = box.ptr;
    return 2;
  }
  return 1;
}

// the source is read again after the copy into a field
int field_copy_then_source_read_ok(int id, Box box, Holder& holder) {
  if (!box.ptr) {
    return 0;
  }
  CtxPtr dep;
  int r = box.ptr->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    holder.held = box.ptr;
    const CtxPtr& again = box.ptr;
    return again->usable() ? 2 : 3;
  }
  return 1;
}

// The first copy is read again by the second one, which makes its own copy of the source, so only
// the second copy is unnecessary.
int member_copied_twice_bad(int id, Box box) {
  if (!box.ptr) {
    return 0;
  }
  CtxPtr dep;
  int r = box.ptr->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    int res = move_on_if_failed(r, box.ptr);
    return res + take(box.ptr);
  }
  return 1;
}

// FN: copying into a field calls the copy assignment on every path, and the call made on a longer
// path still counts as a use of the source after the copy made on a shorter one.
int FN_field_copy_of_variable_on_three_paths_bad(int id, CtxPtr parent, Holder& holder) {
  if (!parent) {
    return 0;
  }
  CtxPtr dep;
  int r = parent->resolve(id, dep);
  if (r != 0 || !dep || !dep->usable()) {
    holder.held = parent;
    return 2;
  }
  return 1;
}

} // namespace copy_path_order

// Reads at the same source location, from a macro: only the read the copy instruction makes itself
// may be skipped, and only for that instruction.
namespace copy_path_order_macro {

struct Box {
  std::shared_ptr<int> ptr;
};

struct Holder {
  std::shared_ptr<int> held;
};

void padding();
bool again();

#define COPY_THEN_READ(p)    \
  holder.held = p;           \
  if (fast) {                \
    const auto& again = p;   \
    return again ? 1 : 2;    \
  }                          \
  return marker

// The short path reads the source after the copy, at the time the long path loads it for its own
// copy, and at the same location: that read still counts, so the copy is needed.
int field_copy_then_read_on_short_path_ok(Box box, bool fast, Holder& holder) {
  int marker = 0;
  if (!fast) {
    padding();
    padding();
    padding();
    padding();
    marker = 7;
  }
  COPY_THEN_READ(box.ptr);
}

int field_copy_never_read_bad(Box box, Holder& holder) {
  holder.held = box.ptr;
  return 0;
}

#define COPY_THEN_LOOP(p) first.held = p; if (stop) return; do { second.held = p; } while (again())

// Two copy instructions into fields of the same name at the same location: the second one reads
// the source after the first, which is therefore needed.
void two_field_copies_at_one_location_ok(Box box, Holder& first, Holder& second, bool stop) {
  COPY_THEN_LOOP(box.ptr);
}

} // namespace copy_path_order_macro

// Reads of the source that the timestamps of other paths cannot order, or that go through an
// alias: the copy's own loads on other paths must not be discounted while such a read can follow.
namespace copy_path_order_later_reads {

struct Box {
  std::shared_ptr<int> ptr;
};

struct Holder {
  std::shared_ptr<int> held;
};

void padding();
bool third_path();

// The shortest of three paths reads the source after the copy, at a timestamp no later than the
// copy recorded for a longer path.
bool field_copy_then_read_on_shortest_path_ok(Box box, int i, Holder& holder) {
  const auto& prior = box.ptr;
  if (i == 1) {
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
  } else if (i == 0) {
  } else {
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
    padding();
  }
  holder.held = box.ptr;
  if (i == 0) {
    return static_cast<bool>(box.ptr);
  }
  return false;
}

bool field_copy_without_later_read_bad(Box box, bool first, bool second, Holder& holder) {
  if (first || second || third_path()) {
    holder.held = box.ptr;
    return true;
  }
  return false;
}

// a reference to the source, bound before the paths fork, is read after the copy
bool field_copy_then_read_through_reference_ok(Box box, bool first, bool second, Holder& holder) {
  const auto& alias = box.ptr;
  if (first || second || third_path()) {
    holder.held = box.ptr;
    return static_cast<bool>(alias);
  }
  return false;
}

// a pointer to the source, taken before the paths fork, is read after the copy
bool field_copy_then_read_through_pointer_ok(Box box, bool first, bool second, Holder& holder) {
  const auto* alias = &box.ptr;
  if (first || second || third_path()) {
    holder.held = box.ptr;
    return static_cast<bool>(*alias);
  }
  return false;
}

bool single_path_copy_with_unused_alias_bad(Box box, Holder& holder) {
  const auto& alias = box.ptr;
  holder.held = box.ptr;
  return true;
}

// FN: any stored address of the source keeps the loads of the copy itself counting, even when the
// alias is never read.
bool FN_field_copy_with_unused_alias_bad(Box box, bool first, bool second, Holder& holder) {
  const auto& alias = box.ptr;
  if (first || second || third_path()) {
    holder.held = box.ptr;
    return true;
  }
  return false;
}

} // namespace copy_path_order_later_reads

// Reads of the source after the copy that the procedure does not show: through an address a callee
// keeps, in a catch block, or in a destructor. The loads of the copy itself must keep counting.
namespace copy_path_order_unseen_reads {

struct Box {
  std::shared_ptr<int> ptr;
};

struct Holder {
  std::shared_ptr<int> held;
};

struct Observer {
  const std::shared_ptr<int>* ptr;
};

bool third_path();
void padding();

static void remember(Observer& out, const std::shared_ptr<int>& source) { out.ptr = &source; }

static Observer observe(const std::shared_ptr<int>& source) { return {&source}; }

static bool read(const Observer& observer) { return static_cast<bool>(*observer.ptr); }

// a callee keeps the address of the source in an out argument
bool field_copy_then_read_through_out_argument_ok(Box box,
                                                  bool first,
                                                  bool second,
                                                  Holder& holder) {
  Observer observer;
  remember(observer, box.ptr);
  if (first || second || third_path()) {
    holder.held = box.ptr;
    return read(observer);
  }
  return false;
}

// a callee keeps the address of the source in the object it returns
bool field_copy_then_read_through_returned_object_ok(Box box,
                                                     bool first,
                                                     bool second,
                                                     Holder& holder) {
  auto observer = observe(box.ptr);
  if (first || second || third_path()) {
    holder.held = box.ptr;
    return read(observer);
  }
  return false;
}

// the catch block is entered from the end of the try block, after the copy
bool field_copy_then_read_in_catch_block_ok(Box box, int i, Holder& holder) {
  static_cast<void>(box.ptr.get());
  try {
    if (i == 1) {
      padding();
      padding();
    } else if (i != 0) {
      padding();
      padding();
      padding();
      padding();
    }
    holder.held = box.ptr;
    if (i == 0) {
      throw 0;
    }
    return true;
  } catch (int) {
    return static_cast<bool>(box.ptr);
  }
}

// a call after the copy may throw into the catch block, which no edge links to the copy
bool field_copy_then_call_then_read_in_catch_block_ok(Box box, int i, Holder& holder) {
  static_cast<void>(box.ptr.get());
  try {
    if (i == 1) {
      padding();
      padding();
    } else if (i != 0) {
      padding();
      padding();
      padding();
      padding();
    }
    if (i < 100) {
      holder.held = box.ptr;
      padding();
      return true;
    }
    padding();
  } catch (int) {
    return static_cast<bool>(box.ptr);
  }
  return false;
}

bool destroyed_nonempty;

struct ObservedBox {
  std::shared_ptr<int> ptr;
  ~ObservedBox() { destroyed_nonempty = static_cast<bool>(ptr); }
};

// the caller destroys the source after the copy, and its destructor reads the member
bool field_copy_with_observing_destructor_ok(ObservedBox box, int i, Holder& holder) {
  static_cast<void>(box.ptr.get());
  if (i == 1) {
    padding();
    padding();
  } else if (i != 0) {
    padding();
    padding();
    padding();
    padding();
  }
  holder.held = box.ptr;
  return true;
}

struct Outer {
  ObservedBox inner;
};

// the same destructor, of the member that holds the source
bool field_copy_with_observing_member_destructor_ok(Outer outer, int i, Holder& holder) {
  static_cast<void>(outer.inner.ptr.get());
  if (i == 1) {
    padding();
    padding();
  } else if (i != 0) {
    padding();
    padding();
    padding();
    padding();
  }
  holder.held = outer.inner.ptr;
  return true;
}

// the destructor is compiler-generated, and nothing reads the source after the copy
bool field_copy_with_compiler_generated_destructor_bad(Box box, int i, Holder& holder) {
  static_cast<void>(box.ptr.get());
  if (i == 1) {
    padding();
    padding();
  } else if (i != 0) {
    padding();
    padding();
    padding();
    padding();
  }
  holder.held = box.ptr;
  return true;
}

} // namespace copy_path_order_unseen_reads
