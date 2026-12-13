/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <new>
#include <utility>
#include <vector>

// no std::make_unique here: this file is also compiled with -std=c++11 by the
// pulse-11 case

namespace shared_ptr_created_storage {

struct Engine {
  int v;
};

struct Holder {
  std::shared_ptr<Engine> engine;
};

struct Outer {
  Holder inner;
  int n;
};

// A member of an object that the function itself creates (a local, or an
// object allocated with new) is not the same object as one that existed when
// the function was called, e.g. an argument that the assignment reads. The
// self-assignment case of the models used to be kept anyway, and in it the
// member kept the null of its default construction, which was then reported as
// dereferenced "from the call to Holder::Holder()".

int copy_into_member_of_local_ok(const std::shared_ptr<Engine>& e) {
  Holder s;
  s.engine = e;
  return s.engine->v;
}

int copy_into_member_of_local_then_use_source_ok(
    const std::shared_ptr<Engine>& e) {
  Holder s;
  s.engine = e;
  return e->v;
}

int move_into_member_of_local_ok(std::shared_ptr<Engine> e) {
  Holder s;
  s.engine = std::move(e);
  return s.engine->v;
}

int copy_into_nested_member_of_local_ok(const std::shared_ptr<Engine>& e) {
  Outer o;
  o.inner.engine = e;
  return e->v;
}

int copy_into_member_of_new_object_ok(const std::shared_ptr<Engine>& e) {
  std::unique_ptr<Holder> s(new Holder);
  s->engine = e;
  return s->engine->v;
}

int move_into_member_of_new_object_ok(std::shared_ptr<Engine> e) {
  std::unique_ptr<Holder> s(new Holder);
  s->engine = std::move(e);
  return s->engine->v;
}

class Setter {
 public:
  void set(const std::shared_ptr<Engine>& e) { engine_ = e; }

 private:
  std::shared_ptr<Engine> engine_;
};

// [Setter::set] keeps its self-assignment case, as its receiver may own its
// argument; that case accesses neither object, so applying it to a local
// receiver does not rule it out
int FP_set_member_of_local_through_method_ok(const Holder& w) {
  Setter c;
  c.set(w.engine);
  return w.engine->v;
}

struct Pixel {
  int value = 1;
};

struct Slot {
  std::shared_ptr<Pixel> pixel;
};

// the vector model creates the storage of the elements, and nothing tells that
// it is older than [slot]: the self-assignment case of the move is kept, and in
// it [slot.pixel] keeps the null of its default construction
int FP_move_vector_element_into_member_of_local_ok() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(std::make_shared<Pixel>());
  int sum = 0;
  for (auto& value : batch) {
    Slot slot;
    slot.pixel = std::move(value);
    sum += slot.pixel->value;
  }
  return sum;
}

// the null pushed into the vector is not tracked to the element: the null
// dereference is found through the self-assignment case of the move, with the
// null of the default construction of [slot.pixel]
int move_null_vector_element_into_member_of_local_bad() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(nullptr);
  int sum = 0;
  for (auto& value : batch) {
    Slot slot;
    slot.pixel = std::move(value);
    sum += slot.pixel->value;
  }
  return sum;
}

// an element of an array or of a vector that the caller passes keeps the case
// too: the move does not carry what the caller put in the element
int move_vector_element_of_argument_into_member_bad(
    std::vector<std::shared_ptr<Pixel>>& batch) {
  Slot slot;
  slot.pixel = std::move(batch[0]);
  return slot.pixel->value;
}

int move_vector_elements_of_argument_into_member_bad(
    std::vector<std::shared_ptr<Pixel>>& batch) {
  int sum = 0;
  for (auto& value : batch) {
    Slot slot;
    slot.pixel = std::move(value);
    sum += slot.pixel->value;
  }
  return sum;
}

int pass_vector_with_null_element_bad() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(nullptr);
  return move_vector_elements_of_argument_into_member_bad(batch);
}

// reported through the self-assignment case of the callee, as on a null element
int FP_pass_vector_with_live_element_ok() {
  std::vector<std::shared_ptr<Pixel>> batch;
  batch.push_back(std::make_shared<Pixel>());
  return move_vector_elements_of_argument_into_member_bad(batch);
}

int move_array_element_of_argument_into_member_bad(
    std::shared_ptr<Pixel>* values) {
  Slot slot;
  slot.pixel = std::move(values[0]);
  return slot.pixel->value;
}

int copy_null_into_member_of_local_bad() {
  std::shared_ptr<Engine> n;
  Holder s;
  s.engine = n;
  return s.engine->v;
}

int move_null_into_member_of_new_object_bad() {
  std::shared_ptr<Engine> n;
  std::unique_ptr<Holder> s(new Holder);
  s->engine = std::move(n);
  return s->engine->v;
}

int use_source_after_move_into_member_of_local_bad(std::shared_ptr<Engine> e) {
  Holder s;
  s.engine = std::move(e);
  return e->v;
}

int unassigned_member_of_local_bad() {
  Holder s;
  return s.engine->v;
}

struct Pair {
  std::shared_ptr<Engine> first;
  std::shared_ptr<Engine> second;
};

int copy_null_between_members_of_local_bad() {
  Pair p;
  p.second = p.first;
  return p.second->v;
}

// a self-assignment that the program does write keeps its case: [Box::assign]
// cannot tell, the caller passes the member to its own object
struct Box {
  std::shared_ptr<Engine> engine;
  void assign(const std::shared_ptr<Engine>& e) { engine = e; }
};

int self_assign_through_method_of_local_bad() {
  Box b;
  b.assign(b.engine);
  return b.engine->v;
}

// Handles that take their token in the body of their constructor, after the
// member was default-constructed. The constructor keeps its self-assignment
// case, as it may be given the address of the member it assigns. A caller rules
// the case out when its handle is a local or a new object and the token is a
// global or belongs to an object that the caller was given.

struct Node;

struct Token {
  explicit Token(Node* o) : owner(o) {}
  Node* owner;
  static std::shared_ptr<Token> sentinel;
};

struct Node {
  std::shared_ptr<Token> token;
  int value;
};

class Handle {
 public:
  explicit Handle(Node* n) {
    token_ = (n != nullptr) ? n->token : Token::sentinel;
  }
  bool expired() const { return token_->owner == nullptr; }
  explicit operator bool() const { return !expired(); }
  bool operator!=(std::nullptr_t) const { return !expired(); }
  Node* get() const { return token_->owner; }

 private:
  std::shared_ptr<Token> token_;
};

class SentinelHandle {
 public:
  SentinelHandle() { token_ = Token::sentinel; }
  bool expired() const { return token_->owner == nullptr; }

 private:
  std::shared_ptr<Token> token_;
};

class NodeHandle {
 public:
  explicit NodeHandle(Node& n) { token_ = n.token; }
  bool expired() const { return token_->owner == nullptr; }

 private:
  std::shared_ptr<Token> token_;
};

class EmptyHandle {
 public:
  bool expired() const { return token_->owner == nullptr; }

 private:
  std::shared_ptr<Token> token_;
};

Node* find_node();

// a node that an unknown call returned is not known to be older than [h]: the
// case stays, and in it the token keeps the null of its default construction
int FP_handle_bool_ok() {
  Handle h(find_node());
  return h ? 1 : 0;
}

int FP_handle_not_equal_nullptr_ok() {
  Handle h(find_node());
  return h != nullptr ? 1 : 0;
}

int handle_get_after_check_ok(Node* n) {
  const Handle h(n);
  if (h && h.get()->value > 0) {
    return 1;
  }
  return 0;
}

int sentinel_handle_ok() {
  SentinelHandle h;
  return h.expired() ? 0 : 1;
}

int node_handle_ok(Node& n) {
  NodeHandle h(n);
  return h.expired() ? 0 : 1;
}

int new_node_handle_ok(Node& n) {
  std::unique_ptr<NodeHandle> h(new NodeHandle(n));
  return h->expired() ? 0 : 1;
}

int empty_handle_bad() {
  EmptyHandle h;
  return h.expired() ? 0 : 1;
}

int handle_of_null_sentinel_bad() {
  Token::sentinel = nullptr;
  Handle h(nullptr);
  return h ? 1 : 0;
}

int node_handle_of_null_token_bad(Node& n) {
  n.token = nullptr;
  NodeHandle h(n);
  return h.expired() ? 0 : 1;
}

class FromSource {
 public:
  explicit FromSource(const std::shared_ptr<Engine>& src) { engine = src; }
  std::shared_ptr<Engine> engine;
};

// the argument is the member that the constructor assigns: a self-assignment
// that leaves it empty
int construct_from_own_member_bad() {
  FromSource s(s.engine);
  return s.engine->v;
}

// Addresses that may be equal stay so. The field of the first element of an
// array is the same address whether it is reached directly or through the
// element, and a constructor can be given the storage of the object it builds.

struct Cell {
  int padding;
  int field;
};

bool same_address(const void* a, const void* b) {
  if (a == b) {
    return true;
  }
  return false;
}

int field_of_new_array_through_element_bad() {
  Cell* cells = new Cell[1];
  const bool equal = same_address(&cells->field, &cells[0].field);
  delete[] cells;
  if (equal) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

Cell* new_cells() { return new Cell[1]; }

int field_of_returned_array_through_element_bad() {
  Cell* cells = new_cells();
  const bool equal = same_address(&cells->field, &cells[0].field);
  delete[] cells;
  if (equal) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int field_of_local_array_through_element_bad() {
  Cell cells[1];
  if (same_address(&cells->field, &cells[0].field)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct InPlace {
  int* value;
  InPlace(void* storage, int* safe)
      : value(same_address(this, storage) ? nullptr : safe) {}
};

int object_built_in_given_storage_bad() {
  alignas(InPlace) static unsigned char storage[sizeof(InPlace)];
  void* addr = storage;
  int safe = 7;
  InPlace* obj = new (addr) InPlace(addr, &safe);
  return *obj->value;
}

// A delegating constructor, or placement new, may give a constructor the
// address of the member it assigns: the two addresses then compare equal.

struct AssignsFromArgument {
  int padding = 1;
  std::shared_ptr<int> p;
  explicit AssignsFromArgument(std::shared_ptr<int>* alias) {
    p = std::move(*alias);
    if (alias == &p) {
      int* q = nullptr;
      *q = 1;
    }
  }
};

void member_given_to_placement_new_bad() {
  alignas(AssignsFromArgument) static unsigned char
      bytes[sizeof(AssignsFromArgument)];
  auto* alias = reinterpret_cast<std::shared_ptr<int>*>(
      bytes + offsetof(AssignsFromArgument, p));
  auto* object = new (bytes) AssignsFromArgument(alias);
  object->~AssignsFromArgument();
}

struct Delegates {
  int padding = 1;
  std::shared_ptr<int> p;
  Delegates() : Delegates(&p) {}
  explicit Delegates(std::shared_ptr<int>* alias) {
    p = *alias;
    if (alias == &p) {
      int* q = nullptr;
      *q = 1;
    }
  }
};

void member_given_by_delegating_constructor_bad() { Delegates d; }

} // namespace shared_ptr_created_storage
