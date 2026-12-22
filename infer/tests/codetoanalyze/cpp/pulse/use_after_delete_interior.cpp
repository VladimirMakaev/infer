/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <new>
#include <stdlib.h>
#include <utility>
#include <vector>

// Reads through a pointer or a reference into an object -- to one of its
// members, or to an element of an array -- taken before the object is
// released. Releasing an object releases its members and elements with it,
// whether the release is in the same procedure or in a callee.

namespace use_after_delete_interior {

struct Part {
  int x = 0;
};

struct Node {
  Part part; // embedded member
  int val = 0; // scalar member
  std::unique_ptr<Part> owned; // member that owns another object
  Part* part_address() { return &part; }
};

Node* make_node() {
  Node* node = new Node();
  node->owned.reset(new Part());
  return node;
}

void destroy(Node* n) { delete n; }

void destroy_indirectly(Node* n) { destroy(n); }

void destroy_if(Node* n, bool b) {
  if (b) {
    delete n;
  }
}

void drop_shared(std::shared_ptr<Node>& n) { n.reset(); }

void drop_unique(std::unique_ptr<Node>& n) { n.reset(); }

void drop_owned(Node* n) { n->owned.reset(); }

std::unique_ptr<Part> take_owned(Node* n) { return std::move(n->owned); }

void destroy_in_place(Node* n) { n->~Node(); }

void construct_in_place(Node* n) { new (n) Node(); }

void destroy_array(int* a) { delete[] a; }

// ---------- true positives: the release is in the same procedure ----------

int delete_read_object_bad() {
  Node* node = make_node();
  delete node;
  return node->val;
}

int delete_read_member_address_bad() {
  Node* node = make_node();
  Part* p = &node->part;
  delete node;
  return p->x;
}

int delete_read_member_reference_bad() {
  Node* node = make_node();
  Part& r = node->part;
  delete node;
  return r.x;
}

// ---------- delete in a callee ----------

int callee_delete_read_object_bad() {
  Node* node = make_node();
  destroy(node);
  return node->val;
}

int callee_delete_read_member_address_bad() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy(node);
  return p->x;
}

int callee_delete_read_scalar_member_address_bad() {
  Node* node = make_node();
  int* p = &node->val;
  destroy(node);
  return *p;
}

int callee_delete_read_member_reference_bad() {
  Node* node = make_node();
  Part& r = node->part;
  destroy(node);
  return r.x;
}

int callee_delete_read_getter_address_bad() {
  Node* node = make_node();
  Part* p = node->part_address();
  destroy(node);
  return p->x;
}

// the smart pointer member itself is part of the deleted object too
bool callee_delete_read_owned_member_address_bad() {
  Node* node = make_node();
  std::unique_ptr<Part>* up = &node->owned;
  destroy(node);
  return up->get() != nullptr;
}

// the owned object is deleted by the smart pointer's destructor, as an object
// of its own
int callee_delete_read_owned_get_bad() {
  Node* node = make_node();
  Part* p = node->owned.get();
  destroy(node);
  return p->x;
}

int two_callees_delete_read_member_address_bad() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy_indirectly(node);
  return p->x;
}

int callee_delete_if_true_read_member_address_bad() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy_if(node, true);
  return p->x;
}

int callee_delete_if_false_read_member_address_ok() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy_if(node, false);
  int x = p->x;
  destroy(node);
  return x;
}

int callee_delete_member_address_rederived_ok() {
  Node* node = make_node();
  Part* p = &node->part;
  int before = p->x;
  destroy(node);
  node = make_node();
  p = &node->part;
  int x = before + p->x;
  destroy(node);
  return x;
}

// another object's member is not part of the deleted one
int callee_delete_other_object_member_ok() {
  Node* node = make_node();
  Node* other = make_node();
  Part* p = &other->part;
  destroy(node);
  int x = p->x;
  destroy(other);
  return x;
}

int callee_delete_array_element_address_bad() {
  int* a = new int[4]();
  int* e = &a[2];
  destroy_array(a);
  return *e;
}

// the pointer into the object is held by another object rather than by a local
struct Cursor {
  Part* current = nullptr;
};

int callee_delete_read_heap_held_member_address_bad(Cursor* cursor) {
  Node* node = make_node();
  cursor->current = &node->part;
  destroy(node);
  return cursor->current->x;
}

int callee_delete_heap_held_member_address_overwritten_ok(Cursor* cursor,
                                                          Part* other) {
  Node* node = make_node();
  cursor->current = &node->part;
  destroy(node);
  cursor->current = other;
  return cursor->current->x;
}

// ---------- the object comes from the caller ----------

// the null checks leave out the paths where the object is null and `delete`
// does nothing
int param_callee_delete_read_member_address_bad(Node* node) {
  if (node == nullptr) {
    return 0;
  }
  Part* p = &node->part;
  destroy(node);
  return p->x;
}

int param_callee_delete_read_heap_held_member_address_bad(Node* node,
                                                          Cursor* cursor) {
  if (node == nullptr) {
    return 0;
  }
  cursor->current = &node->part;
  destroy(node);
  return cursor->current->x;
}

int param_callee_delete_heap_held_member_address_overwritten_ok(Node* node,
                                                                Cursor* cursor,
                                                                Part* other) {
  if (node == nullptr) {
    return 0;
  }
  cursor->current = &node->part;
  destroy(node);
  cursor->current = other;
  return cursor->current->x;
}

int param_callee_delete_other_object_member_ok(Node* node, Node* other) {
  Part* p = &other->part;
  destroy(node);
  return p->x;
}

// ---------- the path goes on after the release ----------

// the member address is invalid but not read: the null dereference that
// follows on the same path is still reported
int callee_delete_hold_member_address_then_null_deref_bad() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy(node);
  int* q = nullptr;
  *q = 1;
  return p != nullptr;
}

int param_callee_delete_hold_member_address_then_null_deref_bad(Node* node) {
  if (node == nullptr) {
    return 0;
  }
  Part* p = &node->part;
  destroy(node);
  int* q = nullptr;
  *q = 1;
  return p != nullptr;
}

// ---------- the owned object only ----------

// releasing what a member points to leaves the members themselves alive
int callee_drop_owned_read_member_address_ok() {
  Node* node = make_node();
  Part* p = &node->part;
  drop_owned(node);
  int x = p->x;
  destroy(node);
  return x;
}

bool callee_drop_owned_read_owned_member_address_ok() {
  Node* node = make_node();
  std::unique_ptr<Part>* up = &node->owned;
  drop_owned(node);
  bool empty = up->get() == nullptr;
  destroy(node);
  return empty;
}

// ---------- moved-from members ----------

bool callee_move_read_owned_member_address_ok() {
  Node* node = make_node();
  std::unique_ptr<Part>* up = &node->owned;
  std::unique_ptr<Part> taken = take_owned(node);
  bool empty = up->get() == nullptr;
  destroy(node);
  return empty;
}

// the owned object was moved out before the delete, so it is still alive
int callee_move_then_delete_read_owned_get_ok() {
  Node* node = make_node();
  Part* p = node->owned.get();
  std::unique_ptr<Part> taken = take_owned(node);
  destroy(node);
  return p->x;
}

// ---------- destruction in place ----------

// the storage of an object destroyed in place survives for a new object to be
// built in it
int callee_destroy_and_construct_in_place_read_member_address_ok() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy_in_place(node);
  construct_in_place(node);
  int x = p->x;
  destroy(node);
  return x;
}

// read before a new object is built: only the object itself is invalid after
// the call, as a callee building a new object in the storage would make valid
// only the object again, not its members
int FN_callee_destroy_in_place_read_member_address_bad() {
  Node* node = make_node();
  Part* p = &node->part;
  destroy_in_place(node);
  int x = p->x;
  construct_in_place(node);
  destroy(node);
  return x;
}

// ---------- the last std::shared_ptr owner released in a callee ----------

int callee_shared_release_read_object_bad() {
  auto node = std::make_shared<Node>();
  Node* raw = node.get();
  drop_shared(node);
  return raw->val;
}

int callee_shared_release_read_member_address_bad() {
  auto node = std::make_shared<Node>();
  Part* p = &node->part;
  drop_shared(node);
  return p->x;
}

int callee_shared_release_read_member_reference_bad() {
  auto node = std::make_shared<Node>();
  Part& r = node->part;
  drop_shared(node);
  return r.x;
}

int callee_shared_release_read_owned_get_bad() {
  auto node = std::make_shared<Node>();
  node->owned.reset(new Part());
  Part* p = node->owned.get();
  drop_shared(node);
  return p->x;
}

int callee_shared_release_member_address_rederived_ok() {
  auto node = std::make_shared<Node>();
  Part* p = &node->part;
  int before = p->x;
  drop_shared(node);
  node = std::make_shared<Node>();
  p = &node->part;
  return before + p->x;
}

// another owner keeps the object alive
int callee_shared_release_other_owner_ok() {
  auto node = std::make_shared<Node>();
  auto keep = node;
  Part* p = &node->part;
  drop_shared(node);
  return p->x;
}

// ---------- the std::unique_ptr owner reset in a callee ----------

int callee_unique_reset_read_object_bad() {
  std::unique_ptr<Node> node(new Node());
  Node* raw = node.get();
  drop_unique(node);
  return raw->val;
}

int callee_unique_reset_read_member_address_bad() {
  std::unique_ptr<Node> node(new Node());
  Part* p = &node->part;
  drop_unique(node);
  return p->x;
}

int callee_unique_reset_member_address_rederived_ok() {
  std::unique_ptr<Node> node(new Node());
  Part* p = &node->part;
  int before = p->x;
  drop_unique(node);
  node.reset(new Node());
  p = &node->part;
  return before + p->x;
}

// ---------- C free in a callee ----------

struct CNode {
  Part part;
  int val;
  int* buffer;
};

CNode* c_make() {
  CNode* n = (CNode*)malloc(sizeof(CNode));
  if (n == nullptr) {
    return nullptr;
  }
  n->part.x = 1;
  n->val = 1;
  n->buffer = nullptr;
  return n;
}

void c_release(CNode* n) { free(n); }

int callee_free_read_object_bad() {
  CNode* n = c_make();
  if (n == nullptr) {
    return 0;
  }
  c_release(n);
  return n->val;
}

int callee_free_read_member_address_bad() {
  CNode* n = c_make();
  if (n == nullptr) {
    return 0;
  }
  Part* p = &n->part;
  c_release(n);
  return p->x;
}

int callee_free_member_address_rederived_ok() {
  CNode* n = c_make();
  if (n == nullptr) {
    return 0;
  }
  Part* p = &n->part;
  int before = p->x;
  c_release(n);
  n = c_make();
  if (n == nullptr) {
    return before;
  }
  p = &n->part;
  int x = before + p->x;
  c_release(n);
  return x;
}

// what a member points to is not part of the freed object
int callee_free_read_pointed_buffer_ok() {
  CNode* n = c_make();
  if (n == nullptr) {
    return 0;
  }
  int* buffer = (int*)malloc(sizeof(int));
  if (buffer == nullptr) {
    c_release(n);
    return 0;
  }
  *buffer = 1;
  n->buffer = buffer;
  c_release(n);
  int x = *buffer;
  free(buffer);
  return x;
}

// ---------- the state that models keep ----------

struct IteratorHolder {
  std::vector<int>::iterator it;
};

void destroy_iterator_holder(IteratorHolder* h) { delete h; }

// the copy of an iterator shares model state with the original, which is not
// part of the object holding the copy
int callee_delete_holder_read_iterator_copy_ok(std::vector<int>& v) {
  std::vector<int>::iterator it = v.begin();
  if (it == v.end()) {
    return 0;
  }
  IteratorHolder* h = new IteratorHolder{it};
  destroy_iterator_holder(h);
  return *it;
}

// the iterator member itself is part of the deleted holder
int callee_delete_holder_read_iterator_member_bad(std::vector<int>& v) {
  std::vector<int>::iterator it = v.begin();
  if (it == v.end()) {
    return 0;
  }
  IteratorHolder* h = new IteratorHolder{it};
  std::vector<int>::iterator* p = &h->it;
  destroy_iterator_holder(h);
  return **p;
}

// ---------- a deallocation function that may keep the storage ----------

struct PoolPart {
  int x;
};

// a class-specific operator delete that keeps the slot for the next object
struct PoolItem {
  int pad;
  PoolPart part;
  static void* operator new(size_t);
  static void operator delete(void*) noexcept;
};

alignas(PoolItem) unsigned char pool[sizeof(PoolItem)];

void* PoolItem::operator new(size_t) { return pool; }

void PoolItem::operator delete(void*) noexcept {}

void drop_pool_item(PoolItem* p) { delete p; }

PoolItem* recreate_pool_item() { return ::new (pool) PoolItem{10, {42}}; }

void drop_and_recreate_pool_item(PoolItem* p) {
  delete p;
  recreate_pool_item();
}

// an identical object is built in the kept slot, so the old member address
// refers to the member of the new object
int callee_pool_delete_recreate_read_member_address_ok() {
  PoolItem* item = new PoolItem{0, {1}};
  PoolPart* part = &item->part;
  drop_pool_item(item);
  PoolItem* current = recreate_pool_item();
  return part->x + current->pad;
}

int callee_pool_delete_and_recreate_read_member_address_ok() {
  PoolItem* item = new PoolItem{0, {1}};
  PoolPart* part = &item->part;
  drop_and_recreate_pool_item(item);
  return part->x;
}

// the read is valid, so the null dereference after it is reported
int callee_pool_recreate_read_member_address_then_null_deref_bad() {
  PoolItem* item = new PoolItem{0, {1}};
  PoolPart* part = &item->part;
  drop_pool_item(item);
  recreate_pool_item();
  int value = part->x;
  int* q = nullptr;
  return value + *q;
}

// no new object is built, but whether the storage survives depends on the
// class-specific operator delete, which is not modelled
int FN_callee_pool_delete_read_member_address_bad() {
  PoolItem* item = new PoolItem{0, {1}};
  PoolPart* part = &item->part;
  drop_pool_item(item);
  return part->x;
}

// the dynamic type selects the deallocation function of a polymorphic object
struct PolymorphicNode {
  virtual ~PolymorphicNode() {}
  Part part;
};

void destroy_polymorphic(PolymorphicNode* n) { delete n; }

int FN_callee_delete_polymorphic_read_member_address_bad() {
  PolymorphicNode* node = new PolymorphicNode();
  Part* p = &node->part;
  destroy_polymorphic(node);
  return p->x;
}

// a member that the callee or the destructor touches is in the callee's heap
// when the object is deleted, and its storage may be kept too

struct PoolPair {
  int a;
  int b;
};

struct PairItem {
  int pad;
  PoolPair pair;
  static void* operator new(size_t);
  static void operator delete(void*) noexcept;
};

alignas(PairItem) unsigned char pair_pool[sizeof(PairItem)];

void* PairItem::operator new(size_t) { return pair_pool; }

void PairItem::operator delete(void*) noexcept {}

void touch_pair(PoolPair*) {}

void touch_and_drop_pair_item(PairItem* item) {
  touch_pair(&item->pair);
  delete item;
}

int read_a_and_drop_pair_item(PairItem* item) {
  int a = item->pair.a;
  delete item;
  return a;
}

int callee_pool_touch_member_recreate_read_nested_address_ok() {
  PairItem* item = new PairItem{0, {0, 1}};
  int* b = &item->pair.b;
  touch_and_drop_pair_item(item);
  PairItem* again = ::new (pair_pool) PairItem{0, {0, 2}};
  return *b + again->pad;
}

int callee_pool_read_sibling_recreate_read_address_ok() {
  PairItem* item = new PairItem{0, {0, 1}};
  int* b = &item->pair.b;
  read_a_and_drop_pair_item(item);
  PairItem* again = ::new (pair_pool) PairItem{0, {0, 2}};
  return *b + again->pad;
}

struct DtorPairItem {
  int pad;
  PoolPair pair;
  ~DtorPairItem() { pair.a = 0; }
  static void* operator new(size_t);
  static void operator delete(void*) noexcept;
};

alignas(DtorPairItem) unsigned char dtor_pair_pool[sizeof(DtorPairItem)];

void* DtorPairItem::operator new(size_t) { return dtor_pair_pool; }

void DtorPairItem::operator delete(void*) noexcept {}

void drop_dtor_pair_item(DtorPairItem* item) { delete item; }

int callee_pool_dtor_writes_sibling_recreate_read_address_ok() {
  DtorPairItem* item = new DtorPairItem();
  item->pair.b = 1;
  int* b = &item->pair.b;
  drop_dtor_pair_item(item);
  DtorPairItem* again = ::new (dtor_pair_pool) DtorPairItem();
  again->pair.b = 2;
  return *b;
}

} // namespace use_after_delete_interior
