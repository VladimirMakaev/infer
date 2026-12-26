/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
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

// Each method below assigns into a field of [this] from a temporary or local,
// whose fields the unknown call leaves without contents. The self-assignment
// case of the shared_ptr model in the assignment operator equates the two
// shared_ptr fields, which would make emptying the source empty the
// destination too. A field of a local is not a field of [this], which existed
// before the local, so that case is dropped when the assignment operator is
// called.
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

int assign_from_unknown_call_ok() {
  Holder h;
  return h.assign_from_unknown_call();
}

int assign_from_unknown_call_through_local_ok() {
  Holder h;
  return h.assign_from_unknown_call_through_local();
}

int guarded_assign_from_unknown_call_ok() {
  Holder h;
  return h.guarded_assign_from_unknown_call();
}

int no_reset_assign_from_unknown_call_ok() {
  Holder h;
  return h.no_reset_assign_from_unknown_call();
}

int cross_assign_from_unknown_call_ok() {
  Holder h;
  return h.cross_assign_from_unknown_call();
}

int move_field_of_unknown_result_ok() {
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

// two locals are two objects
int move_into_from_unknown_call_ok() {
  Ref a{std::make_shared<Item>()};
  Ref b = make_ref();
  return move_into(a, b);
}

int move_into_distinct_locals_ok() {
  Ref a{std::make_shared<Item>()};
  Ref b{std::make_shared<Item>()};
  return move_into(a, b);
}

// A union and its active member are one object, so this is a self move:
// emptying the source empties the destination.
union RefPair {
  Ref a;
  Ref b;
  RefPair() : a(std::make_shared<Item>()) {}
  ~RefPair() { a.~Ref(); }
};

int move_into_union_member_alias_bad() {
  RefPair u;
  return move_into(u.a, *reinterpret_cast<Ref*>(&u));
}

// The address that unknown code returns may be a field of the local, so the
// equality is kept, here and in the next tests where the two really are one
// object.
struct Embedded {
  int pad;
  Ref ref{std::make_shared<Item>()};
};

Ref& unknown_ref_identity(Ref& ref);
Ref& unknown_ref_projection(Embedded& owner);
void unknown_stash_ref(Ref* ref);
Ref* unknown_fetch_ref();

int move_into_ref_from_unknown_identity_bad() {
  Embedded e;
  return move_into(e.ref, unknown_ref_identity(e.ref));
}

int move_into_ref_from_unknown_projection_bad() {
  Embedded e;
  return move_into(e.ref, unknown_ref_projection(e));
}

int move_into_ref_round_trip_through_unknown_calls_bad() {
  Embedded e;
  unknown_stash_ref(&e.ref);
  return move_into(e.ref, *unknown_fetch_ref());
}

// Not the same object, but nothing shows that the field never escaped.
int FP_move_into_ref_from_unknown_pointer_ok() {
  Embedded e;
  return move_into(e.ref, *unknown_fetch_ref());
}

// a field of an address computed from the local is kept too
int move_into_ref_of_container_of_bad() {
  Embedded e;
  char* raw = reinterpret_cast<char*>(&e.ref);
  Embedded* owner = reinterpret_cast<Embedded*>(raw - offsetof(Embedded, ref));
  return move_into(e.ref, owner->ref);
}

int move_into_ref_at_offset_bad() {
  Embedded e;
  Ref* ref =
      reinterpret_cast<Ref*>(reinterpret_cast<char*>(&e) + offsetof(Embedded, ref));
  return move_into(e.ref, *ref);
}

// The same rule for any equality that a summary needs, here a comparison.
struct Cell {
  int* p;
};

struct Pair {
  int pad;
  Cell cell;
  Cell other_cell;
};

int null_if_same(const Cell* a, const Cell* b) {
  if (a != b) {
    return 0;
  }
  int* q = nullptr;
  return *q;
}

// a parameter is older than the local
int parameter_and_field_of_local_ok(const Cell* param) {
  Pair pair;
  return null_if_same(&pair.cell, param);
}

const Cell* unknown_identity(const Cell* cell);
const Cell* unknown_field(const Pair* pair);
void unknown_stash(const Cell* cell);
const Cell* unknown_fetch();

int field_from_unknown_identity_bad() {
  Pair pair;
  return null_if_same(&pair.cell, unknown_identity(&pair.cell));
}

int field_from_unknown_projection_bad() {
  Pair pair;
  return null_if_same(&pair.cell, unknown_field(&pair));
}

int field_round_trip_through_unknown_calls_bad() {
  Pair pair;
  unknown_stash(&pair.cell);
  return null_if_same(&pair.cell, unknown_fetch());
}

struct SelfCell {
  const Cell* alias;
  Cell cell;
};

int overwritten_self_pointer_bad() {
  SelfCell self_cell;
  self_cell.alias = unknown_identity(&self_cell.cell);
  const Cell* saved = self_cell.alias;
  self_cell.alias = nullptr;
  return null_if_same(&self_cell.cell, saved);
}

struct Node {
  Node* self;
  Cell cell;
};

void unknown_init(Node* node); // may set node->self = node

int field_of_unknown_self_pointer_bad() {
  Node node;
  unknown_init(&node);
  return null_if_same(&node.cell, &node.self->cell);
}

int field_of_container_of_bad() {
  Pair pair;
  char* raw = reinterpret_cast<char*>(&pair.cell);
  Pair* owner = reinterpret_cast<Pair*>(raw - offsetof(Pair, cell));
  return null_if_same(&pair.cell, &owner->cell);
}

int container_of_unknown_self_pointer_bad() {
  Node node;
  unknown_init(&node);
  char* raw = reinterpret_cast<char*>(&node.self->cell);
  Node* owner = reinterpret_cast<Node*>(raw - offsetof(Node, cell));
  return null_if_same(&node.cell, &owner->cell);
}

// A pointer read from memory is kept too, even from a global or from what a
// parameter points to: unknown code given the address may have stored it there.
extern const Cell* saved_cell;
void unknown_save(const Cell* cell); // may store it in saved_cell

struct Registry {
  const Cell* held;
};

void unknown_register(Registry* registry, const Cell* cell); // may store it in held

int null_if_held(const Cell* cell, const Registry* registry) {
  if (registry->held != cell) {
    return 0;
  }
  int* q = nullptr;
  return *q;
}

int field_saved_in_global_bad() {
  Pair pair;
  unknown_save(&pair.cell);
  return null_if_same(&pair.cell, saved_cell);
}

int field_registered_in_parameter_bad(Registry* registry) {
  Pair pair;
  unknown_register(registry, &pair.cell);
  return null_if_same(&pair.cell, registry->held);
}

int field_registered_in_parameter_compared_in_callee_bad(Registry* registry) {
  Pair pair;
  unknown_register(registry, &pair.cell);
  return null_if_held(&pair.cell, registry);
}

struct Service {
  Registry registry;
  void subscribe(const Cell* cell); // may store it in registry.held

  int field_registered_in_member_bad() {
    Pair pair;
    subscribe(&pair.cell);
    return null_if_same(&pair.cell, registry.held);
  }
};

// Nothing was registered, but nothing shows that either.
int FP_field_and_parameter_memory_ok(const Registry* registry) {
  Pair pair;
  return null_if_held(&pair.cell, registry);
}

extern Ref* saved_ref;
void unknown_save_ref(Ref* ref); // may store it in saved_ref

struct RefRegistry {
  Ref* held;
};

void unknown_register_ref(RefRegistry* registry, Ref* ref); // may store it in held

int move_into_ref_saved_in_global_bad() {
  Embedded e;
  unknown_save_ref(&e.ref);
  return move_into(e.ref, *saved_ref);
}

int move_into_ref_registered_in_parameter_bad(RefRegistry* registry) {
  Embedded e;
  unknown_register_ref(registry, &e.ref);
  return move_into(e.ref, *registry->held);
}

// what a parameter points to existed before the local
int move_into_ref_from_parameter_ok(Ref* param) {
  Embedded e;
  return move_into(e.ref, *param);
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
