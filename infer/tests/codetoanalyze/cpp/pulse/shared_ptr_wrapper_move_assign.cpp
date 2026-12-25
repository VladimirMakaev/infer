/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <utility>

namespace shared_ptr_wrapper_move_assign {

struct Item {
  int x;
};

// A wrapper around a std::shared_ptr whose move assignment empties its source.
struct Ref {
  std::shared_ptr<Item> ptr;
  explicit Ref(std::shared_ptr<Item> p) : ptr(std::move(p)) {}
  Ref(Ref&& other) noexcept = default;
  Ref& operator=(Ref&& other) noexcept {
    ptr = std::move(other.ptr);
    other.ptr = nullptr;
    return *this;
  }
  Item* operator->() const noexcept { return ptr.get(); }
};

// The same, with the usual guard against self-assignment.
struct GuardedRef {
  std::shared_ptr<Item> ptr;
  explicit GuardedRef(std::shared_ptr<Item> p) : ptr(std::move(p)) {}
  GuardedRef& operator=(GuardedRef&& other) noexcept {
    if (this != &other) {
      ptr = std::move(other.ptr);
      other.ptr = nullptr;
    }
    return *this;
  }
  Item* operator->() const noexcept { return ptr.get(); }
};

// The same, without emptying the source.
struct NoResetRef {
  std::shared_ptr<Item> ptr;
  explicit NoResetRef(std::shared_ptr<Item> p) : ptr(std::move(p)) {}
  NoResetRef& operator=(NoResetRef&& other) noexcept {
    ptr = std::move(other.ptr);
    return *this;
  }
  Item* operator->() const noexcept { return ptr.get(); }
};

// Assigned from another class: source and destination are different fields.
struct Source {
  std::shared_ptr<Item> q;
};

struct CrossRef {
  std::shared_ptr<Item> ptr;
  explicit CrossRef(std::shared_ptr<Item> p) : ptr(std::move(p)) {}
  CrossRef& operator=(Source&& s) noexcept {
    ptr = std::move(s.q);
    s.q = nullptr;
    return *this;
  }
  Item* operator->() const noexcept { return ptr.get(); }
};

struct Box {
  std::shared_ptr<Item> sp;
};

// no definitions: calls to these are unknown calls
Ref make_ref();
GuardedRef make_guarded_ref();
NoResetRef make_no_reset_ref();
Source make_source();
Box make_box();
std::shared_ptr<Item> make_item();

Ref make_defined_ref() { return Ref(std::make_shared<Item>()); }

void move_then_reset(std::shared_ptr<Item>* dst, std::shared_ptr<Item>* src) {
  *dst = std::move(*src);
  *src = nullptr;
}

// Each method below assigns into a field of [this]. The caller builds the
// object, so [this] is a different object from the temporary or local that is
// moved from, whose fields the unknown call leaves without contents. The
// self-assignment case of the shared_ptr model in the assignment operator
// equates the two shared_ptr fields anyway, so emptying the source looks like
// emptying the destination. With C++11 a named local initialized from the call
// is move-constructed from the temporary, which gives its fields contents, and
// the through-local, field-of-result and [move_into] cases are not reported.
struct Holder {
  Ref ref{std::make_shared<Item>()};
  GuardedRef guarded{std::make_shared<Item>()};
  NoResetRef no_reset{std::make_shared<Item>()};
  CrossRef cross{std::make_shared<Item>()};
  std::shared_ptr<Item> plain{std::make_shared<Item>()};

  int assign_from_unknown_call() {
    ref = make_ref();
    return ref->x;
  }

  int assign_from_unknown_call_through_local() {
    Ref tmp = make_ref();
    ref = std::move(tmp);
    return ref->x;
  }

  int guarded_assign_from_unknown_call() {
    guarded = make_guarded_ref();
    return guarded->x;
  }

  int no_reset_assign_from_unknown_call() {
    no_reset = make_no_reset_ref();
    return no_reset->x;
  }

  int cross_assign_from_unknown_call() {
    cross = make_source();
    return cross->x;
  }

  int move_field_of_unknown_result() {
    Box b = make_box();
    move_then_reset(&plain, &b.sp);
    return plain->x;
  }

  int assign_from_defined_call() {
    ref = make_defined_ref();
    return ref->x;
  }

  int assign_plain_from_unknown_call() {
    plain = make_item();
    return plain->x;
  }

  int use_moved_from_local() {
    Ref tmp = make_ref();
    ref = std::move(tmp);
    return tmp->x;
  }

  int assign_null() {
    ref = Ref(nullptr);
    return ref->x;
  }
};

int FP_assign_from_unknown_call_ok() {
  Holder h;
  return h.assign_from_unknown_call();
}

int FP_assign_from_unknown_call_through_local_ok() {
  Holder h;
  return h.assign_from_unknown_call_through_local();
}

int FP_guarded_assign_from_unknown_call_ok() {
  Holder h;
  return h.guarded_assign_from_unknown_call();
}

int FP_no_reset_assign_from_unknown_call_ok() {
  Holder h;
  return h.no_reset_assign_from_unknown_call();
}

int FP_cross_assign_from_unknown_call_ok() {
  Holder h;
  return h.cross_assign_from_unknown_call();
}

int FP_move_field_of_unknown_result_ok() {
  Holder h;
  return h.move_field_of_unknown_result();
}

// the callee has a body, so the temporary's fields have contents and the two
// shared_ptr objects cannot be the same one
int assign_from_defined_call_ok() {
  Holder h;
  return h.assign_from_defined_call();
}

// no user-defined assignment operator in between: the shared_ptr returned by
// the unknown call is itself a temporary, never the member
int assign_plain_from_unknown_call_ok() {
  Holder h;
  return h.assign_plain_from_unknown_call();
}

// the moved-from local really is empty
int use_moved_from_local_bad() {
  Holder h;
  return h.use_moved_from_local();
}

int assign_null_bad() {
  Holder h;
  return h.assign_null();
}

// the parameters may be the same object
int move_into(Ref& dst, Ref& src) {
  dst = std::move(src);
  return dst->x;
}

int FP_move_into_from_unknown_call_ok() {
  Ref a{std::make_shared<Item>()};
  Ref b = make_ref();
  return move_into(a, b);
}

int move_into_distinct_locals_ok() {
  Ref a{std::make_shared<Item>()};
  Ref b{std::make_shared<Item>()};
  return move_into(a, b);
}

// A real self move-assignment: the reset empties the wrapper. Not reported:
// the self-assignment case of the model does not survive the call when the
// caller passes the same object twice.
int FN_self_move_assign_bad() {
  Ref r{std::make_shared<Item>()};
  r = std::move(r);
  return r->x;
}

int FN_move_into_same_object_bad() {
  Ref r{std::make_shared<Item>()};
  return move_into(r, r);
}

} // namespace shared_ptr_wrapper_move_assign
