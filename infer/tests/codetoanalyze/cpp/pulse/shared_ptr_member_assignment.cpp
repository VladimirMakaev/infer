/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <utility>
#include <vector>

// Assigning an object that holds a shared_ptr runs the assignment operator the
// compiler writes for its class, which assigns the shared_ptr member. That must
// not make the two objects share one member.

namespace shared_ptr_member_assignment {

struct Holder {
  std::shared_ptr<int> p;
};

struct Outer {
  Holder inner;
  int tag = 0;
};

template <typename T>
struct Message {
  std::shared_ptr<const int> bytes; // keeps [root] alive
  const T* root = nullptr;
};

// no bodies
Holder make_holder();
Outer make_outer();
Message<int> make_message();

// [h] takes the object of the temporary, which is destroyed empty
int move_assign_from_temporary_ok() {
  Holder h;
  h = make_holder();
  return h.p == nullptr ? 0 : *h.p;
}

int move_assign_message_from_temporary_ok() {
  Message<int> msg;
  {
    msg = make_message();
  }
  return msg.root == nullptr ? 0 : *msg.root;
}

// the same through the assignment operator of a member
int move_assign_nested_from_temporary_ok() {
  Outer o;
  o = make_outer();
  return o.inner.p == nullptr ? 0 : *o.inner.p;
}

int copy_assign_from_local_ok() {
  Holder h;
  const Holder src = make_holder();
  h = src;
  return h.p == nullptr ? 0 : *h.p;
}

// the copy keeps the object alive after the source dies
int copy_assign_then_source_dies_ok() {
  Holder h;
  {
    Holder src;
    src.p = std::make_shared<int>(1);
    h = src;
  }
  return *h.p;
}

// assigning an object to itself changes nothing, and copies nothing either
int self_copy_assign_ok() {
  Holder h;
  h.p = std::make_shared<int>(1);
  Holder& same = h;
  h = same;
  return *h.p;
}

int self_move_assign_ok() {
  Holder h;
  h.p = std::make_shared<int>(1);
  Holder& same = h;
  h = std::move(same);
  return *h.p;
}

void copy_assign(Holder& dst, const Holder& src) { dst = src; }

int call_copy_assign_same_object_ok() {
  Holder h;
  h.p = std::make_shared<int>(1);
  copy_assign(h, h);
  return *h.p;
}

// the object assigned to [h] dies with [h], the only owner
int read_after_assigned_owner_dies_bad() {
  int* raw;
  {
    Holder h;
    Holder src;
    src.p = std::make_shared<int>(1);
    h = std::move(src);
    raw = h.p.get();
  }
  return *raw;
}

// assigning over the only owner deletes its object
int read_after_owner_overwritten_bad() {
  Holder h;
  h.p = std::make_shared<int>(1);
  int* raw = h.p.get();
  h = make_holder();
  return *raw;
}

// the moved-from object is empty
int read_through_moved_from_bad() {
  Holder src;
  src.p = std::make_shared<int>(1);
  Holder h;
  h = std::move(src);
  return *src.p;
}

// two control blocks own one object, and the first one to die deletes it
int read_after_second_owner_of_raw_pointer_dies_bad() {
  int* raw = new int(1);
  Holder h;
  h.p = std::shared_ptr<int>(raw);
  {
    Holder other;
    other.p = std::shared_ptr<int>(raw);
  }
  return *h.p;
}

// when the caller passes the same holder twice, it is emptied before it is
// assigned to itself
int reset_then_self_assign_bad(Holder& dst, Holder& src) {
  dst.p.reset();
  dst = src;
  return *dst.p;
}

int call_reset_then_self_assign_bad() {
  Holder h;
  h.p = std::make_shared<int>(1);
  return reset_then_self_assign_bad(h, h);
}

// two cells of one array are one object when the caller passes the same index
int reset_then_copy_cell_bad(std::shared_ptr<int>* cells, unsigned i, unsigned j) {
  cells[i].reset();
  cells[i] = cells[j];
  return *cells[i];
}

int call_copy_cell_same_index_bad() {
  std::shared_ptr<int> cells[2] = {std::make_shared<int>(1),
                                   std::make_shared<int>(2)};
  return reset_then_copy_cell_bad(cells, 1, 1);
}

int call_copy_cell_distinct_index_ok() {
  std::shared_ptr<int> cells[2] = {std::make_shared<int>(1),
                                   std::make_shared<int>(2)};
  return reset_then_copy_cell_bad(cells, 0, 1);
}

int reset_then_move_cell_bad(std::shared_ptr<int>* cells, unsigned i, unsigned j) {
  cells[i].reset();
  cells[i] = std::move(cells[j]);
  return *cells[i];
}

int call_move_cell_same_index_bad() {
  std::shared_ptr<int> cells[2] = {std::make_shared<int>(1),
                                   std::make_shared<int>(2)};
  return reset_then_move_cell_bad(cells, 1, 1);
}

int call_move_cell_distinct_index_ok() {
  std::shared_ptr<int> cells[2] = {std::make_shared<int>(1),
                                   std::make_shared<int>(2)};
  return reset_then_move_cell_bad(cells, 0, 1);
}

struct Cells {
  std::shared_ptr<int> p[2];
};

int reset_then_move_member_cell_bad(Cells& cells, unsigned i, unsigned j) {
  cells.p[i].reset();
  cells.p[i] = std::move(cells.p[j]);
  return *cells.p[i];
}

int call_move_member_cell_same_index_bad() {
  Cells cells{{std::make_shared<int>(1), std::make_shared<int>(2)}};
  return reset_then_move_member_cell_bad(cells, 1, 1);
}

int call_move_member_cell_distinct_index_ok() {
  Cells cells{{std::make_shared<int>(1), std::make_shared<int>(2)}};
  return reset_then_move_member_cell_bad(cells, 0, 1);
}

// [(cells + 1)[j]] is [cells[i]] when [i] is [j + 1]
int reset_then_move_shifted_cell_bad(std::shared_ptr<int>* cells,
                                     unsigned i,
                                     unsigned j) {
  cells[i].reset();
  cells[i] = std::move((cells + 1)[j]);
  return *cells[i];
}

int reset_then_copy_shifted_cell_bad(std::shared_ptr<int>* cells,
                                     unsigned i,
                                     unsigned j) {
  cells[i].reset();
  cells[i] = (cells + 1)[j];
  return *cells[i];
}

// [(cells + 1)[i]] is never [cells[i]]
int reset_then_move_next_cell_ok(std::shared_ptr<int>* cells, unsigned i) {
  cells[i].reset();
  cells[i] = std::move((cells + 1)[i]);
  return *cells[i];
}

// FP: the copy also considers [(cells + 1)[i]] null, and nothing reaches the
// computed address [cells + 1] from [cells], so that case keeps no condition on
// the arguments and is reported; the reset of [cells[i]] is not
int FP_reset_then_copy_next_cell_ok(std::shared_ptr<int>* cells, unsigned i) {
  cells[i].reset();
  cells[i] = (cells + 1)[i];
  return *cells[i];
}

// the same member of two elements of one array
int reset_then_move_element_member_bad(Holder* holders,
                                       unsigned i,
                                       unsigned j) {
  holders[i].p.reset();
  holders[i].p = std::move(holders[j].p);
  return *holders[i].p;
}

int call_move_element_member_same_bad() {
  Holder holders[2] = {{std::make_shared<int>(1)}, {std::make_shared<int>(2)}};
  return reset_then_move_element_member_bad(holders, 1, 1);
}

int call_move_element_member_distinct_ok() {
  Holder holders[2] = {{std::make_shared<int>(1)}, {std::make_shared<int>(2)}};
  return reset_then_move_element_member_bad(holders, 0, 1);
}

int reset_then_copy_element_member_bad(Holder* holders,
                                       unsigned i,
                                       unsigned j) {
  holders[i].p.reset();
  holders[i].p = holders[j].p;
  return *holders[i].p;
}

int call_copy_element_member_same_bad() {
  Holder holders[2] = {{std::make_shared<int>(1)}, {std::make_shared<int>(2)}};
  return reset_then_copy_element_member_bad(holders, 1, 1);
}

int call_copy_element_member_distinct_ok() {
  Holder holders[2] = {{std::make_shared<int>(1)}, {std::make_shared<int>(2)}};
  return reset_then_copy_element_member_bad(holders, 0, 1);
}

// no body: may own its object while storing a null pointer, as
// [std::shared_ptr<int>(owner, nullptr)] does
std::shared_ptr<int> make_owner_of_null();

// assigning an owner to itself keeps its ownership
int self_copy_keeps_owner_of_null_ok() {
  std::shared_ptr<int> owner = make_owner_of_null();
  if (owner.get() != nullptr || owner.use_count() < 2) {
    return 0;
  }
  std::shared_ptr<int>& same = owner;
  owner = same;
  if (owner.use_count() == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int self_copy_keeps_owner_of_null_bad() {
  std::shared_ptr<int> owner(std::make_shared<int>(1),
                             static_cast<int*>(nullptr));
  std::shared_ptr<int> other_owner = owner;
  std::shared_ptr<int>& same = owner;
  owner = same;
  if (owner.use_count() == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the old object is destroyed once the target holds the new one, so its
// destructor sees the new object there; [make_shared] builds the new one
// from [nullptr] arguments
struct Watcher {
  std::shared_ptr<Watcher>* owner;
  int* seen;
  int tag;
  Watcher(std::shared_ptr<Watcher>* owner, int* seen, int tag)
      : owner(owner), seen(seen), tag(tag) {}
  ~Watcher() {
    if (owner != nullptr) {
      *seen = (*owner)->tag;
    }
  }
};

int destructor_sees_old_object_after_move_ok() {
  int seen = 0;
  std::shared_ptr<Watcher> dst;
  dst = std::make_shared<Watcher>(&dst, &seen, 1);
  std::shared_ptr<Watcher> src =
      std::make_shared<Watcher>(nullptr, nullptr, 2);
  dst = std::move(src);
  if (seen == 1) {
    int* p = nullptr;
    return *p;
  }
  return seen;
}

int destructor_sees_new_object_after_move_bad() {
  int seen = 0;
  std::shared_ptr<Watcher> dst;
  dst = std::make_shared<Watcher>(&dst, &seen, 1);
  std::shared_ptr<Watcher> src =
      std::make_shared<Watcher>(nullptr, nullptr, 2);
  dst = std::move(src);
  if (seen == 2) {
    int* p = nullptr;
    return *p;
  }
  return seen;
}

int destructor_sees_old_object_after_copy_ok() {
  int seen = 0;
  std::shared_ptr<Watcher> dst;
  dst = std::make_shared<Watcher>(&dst, &seen, 1);
  std::shared_ptr<Watcher> src =
      std::make_shared<Watcher>(nullptr, nullptr, 2);
  dst = src;
  if (seen == 1) {
    int* p = nullptr;
    return *p;
  }
  return seen;
}

int destructor_sees_new_object_after_copy_bad() {
  int seen = 0;
  std::shared_ptr<Watcher> dst;
  dst = std::make_shared<Watcher>(&dst, &seen, 1);
  std::shared_ptr<Watcher> src =
      std::make_shared<Watcher>(nullptr, nullptr, 2);
  dst = src;
  if (seen == 2) {
    int* p = nullptr;
    return *p;
  }
  return seen;
}

// [make_shared] forwards an [int] to the constructor taking one, and a
// [nullptr] to the one taking a pointer
struct Tagged {
  int* seen;
  int kind;
  Tagged(int* seen, int tag) : seen(seen), kind(1) {}
  Tagged(int code, int tag) : seen(nullptr), kind(2) {}
};

struct PointerTagged {
  int* seen;
  int kind;
  PointerTagged(int* seen, int tag) : seen(seen), kind(1) {}
};

int int_argument_selects_int_constructor_bad() {
  auto t = std::make_shared<Tagged>(3, 4);
  if (t->kind == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int int_argument_selects_int_constructor_ok() {
  auto t = std::make_shared<Tagged>(3, 4);
  if (t->kind != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int null_argument_selects_pointer_constructor_bad() {
  auto t = std::make_shared<PointerTagged>(nullptr, 4);
  if (t->kind == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int null_argument_selects_pointer_constructor_ok() {
  auto t = std::make_shared<PointerTagged>(nullptr, 4);
  if (t->kind != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the frontend gives [std::nullptr_t] the type [int], so with a constructor
// taking an [int] as well that one is chosen
int FP_null_argument_with_int_overload_ok() {
  auto t = std::make_shared<Tagged>(nullptr, 4);
  if (t->kind == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// an assignment operator written out may copy before it notices that the two
// objects are one, so assigning such an object to itself still copies
struct CopiesBeforeSelfCheck {
  std::vector<int> data;
  CopiesBeforeSelfCheck() : data(100, 0) {}
  CopiesBeforeSelfCheck(const CopiesBeforeSelfCheck&) = default;
  CopiesBeforeSelfCheck(CopiesBeforeSelfCheck&&) = default;
  CopiesBeforeSelfCheck& operator=(const CopiesBeforeSelfCheck& other) {
    std::vector<int> copy(other.data);
    if (this != &other) {
      data.swap(copy);
    }
    return *this;
  }
  CopiesBeforeSelfCheck& operator=(CopiesBeforeSelfCheck&&) = default;
};

std::size_t self_copy_assign_written_out_bad() {
  CopiesBeforeSelfCheck c;
  CopiesBeforeSelfCheck& same = c;
  c = same;
  return c.data.size();
}

} // namespace shared_ptr_member_assignment
