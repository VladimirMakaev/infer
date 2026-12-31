/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

// ::delete calls the global deallocation function, and a member template is never a usual
// deallocation function: these deletes release the storage.

struct ArenaNode {
  int value;
  template <class A>
  static void operator delete(void* p, A& arena) noexcept;
};

void destroy_arena(ArenaNode* p) { ::delete p; }

int arena_field_after_global_delete_bad() {
  ArenaNode* p = ::new ArenaNode();
  int* f = &p->value;
  destroy_arena(p);
  return *f;
}

struct ArenaBase {
  template <class A>
  static void operator delete(void* p, A& arena) noexcept;
};

struct UsingArenaNode : ArenaBase {
  using ArenaBase::operator delete;
  int value;
};

void destroy_using_arena(UsingArenaNode* p) { ::delete p; }

int using_arena_field_after_global_delete_bad() {
  UsingArenaNode* p = ::new UsingArenaNode();
  int* f = &p->value;
  destroy_using_arena(p);
  return *f;
}

struct ArenaArrayNode {
  int value;
  template <class A>
  static void operator delete[](void* p, A& arena) noexcept;
};

void destroy_arena_array(ArenaArrayNode* p) { ::delete[] p; }

int arena_element_after_global_array_delete_bad() {
  ArenaArrayNode* p = ::new ArenaArrayNode[1];
  int* f = &p[0].value;
  destroy_arena_array(p);
  return *f;
}

struct PlainNode {
  int value;
};

void destroy_plain_global(PlainNode* p) { ::delete p; }

int plain_field_after_global_delete_bad() {
  PlainNode* p = ::new PlainNode();
  int* f = &p->value;
  destroy_plain_global(p);
  return *f;
}

// The frontend does not know that a delete-expression is ::delete, so a class's non-template
// operator delete, even a placement one, still means that the storage may be kept.

struct PlacementNode {
  int value;
  static void operator delete(void* p, void* q) noexcept;
};

void destroy_placement(PlacementNode* p) { ::delete p; }

int FN_placement_field_after_global_delete_bad() {
  PlacementNode* p = ::new PlacementNode();
  int* f = &p->value;
  destroy_placement(p);
  return *f;
}

struct UsualNode {
  int value;
  static void operator delete(void* p) noexcept;
};

void destroy_usual_global(UsualNode* p) { ::delete p; }

int FN_usual_field_after_global_delete_bad() {
  UsualNode* p = ::new UsualNode();
  int* f = &p->value;
  destroy_usual_global(p);
  return *f;
}
