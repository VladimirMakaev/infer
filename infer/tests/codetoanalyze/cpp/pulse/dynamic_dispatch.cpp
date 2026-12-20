/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "dynamic_dispatch.h"

namespace dynamic_dispatch {

struct Base {
  virtual int foo() { return 32; }
};

struct Derived : Base {
  int foo() { return 52; }
};

Base getDerived() { return Derived{}; }

Base* getDerivedPtr() { return new Derived(); }

void dispatch_to_Base_bad() {
  Base base{};
  if (base.foo() == 32) {
    int* p = nullptr;
    *p = 42;
  }
}

// FN because we do not track dynamic types unless it's a heap allocation
// initiated by new()
void FN_dispatch_to_Derived_bad() {
  Base derived = getDerived();
  if (derived.foo() == 52) {
    int* p = nullptr;
    *p = 42;
  }
}

void dispatch_to_Derived_ptr_bad() {
  Base* derived = getDerivedPtr();
  if (derived->foo() == 52) {
    int* p = nullptr;
    *p = 42;
  }
}

struct Shape;

struct Node {
  virtual ~Node() {}
  virtual Shape* asShape() { return nullptr; }
};

struct Shape : Node {
  Shape* asShape() override { return this; }
  int sides;
};

// the receiver may be a [Shape], so the call may return non-null
int downcast_unknown_receiver_bad(Node* node) {
  Shape* shape = node->asShape();
  if (shape == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p + shape->sides;
}

int downcast_stack_object_bad() {
  Shape shape;
  Node* node = &shape;
  if (node->asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

int downcast_base_stack_object_ok() {
  Node base;
  Node* node = &base;
  if (node->asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

struct Resource {
  virtual ~Resource() { release(); }
  virtual void release() {}
};

struct File : Resource {
  void release() override {}
};

void use_file(const File& file);

// the destructor of the const temporary is specialized for its dynamic type
int destroy_const_temporary_bad() {
  use_file(File());
  int* p = nullptr;
  return *p;
}

// objects in fields, array elements and parameters passed by value have exactly their static type
struct NodeHolder {
  Node node;
  Node nodes[2];
};

int downcast_field_ok(NodeHolder* holder) {
  if (holder->node.asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

int downcast_array_element_ok(NodeHolder* holder) {
  if (holder->nodes[1].asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

int downcast_by_value_param_ok(Node node) {
  if (node.asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

int downcast_reference_param_bad(Node& node) {
  if (node.asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

// [nodes] may point to a [Shape]
int downcast_pointer_subscript_bad(Node* nodes) {
  if (nodes[0].asShape() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

struct Edge : Node {};

// only the sibling [Shape] overrides [asShape()], so the body in [Node] is used
int downcast_sibling_override_bad(Edge* edge) {
  Shape* shape = edge->asShape();
  return shape->sides;
}

bool is_shape(Node* node) { return node->asShape() != nullptr; }

// [is_shape] is specialized for the dynamic type of [node]
int is_shape_heap_base_object_ok() {
  Node* node = new Node();
  bool shape = is_shape(node);
  delete node;
  if (shape) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int is_shape_stack_base_object_ok() {
  Node base;
  if (is_shape(&base)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// [Edge] inherits [asShape()] from [Node]
int is_shape_stack_sibling_object_ok() {
  Edge edge;
  if (is_shape(&edge)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Visitor {
  virtual Shape* visit() = 0;
};

struct NullVisitor : Visitor {
  Shape* visit() override { return nullptr; }
};

bool visits_shape(Visitor* visitor) { return visitor->visit() != nullptr; }

// the type of a local object is recorded even when the only method its class
// overrides is pure virtual, so [visits_shape] is specialized for it
int visits_shape_stack_object_ok() {
  NullVisitor visitor;
  if (visits_shape(&visitor)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct ShapeVisitor : Visitor {
  Shape shape;
  Shape* visit() override { return &shape; }
};

int visits_shape_stack_object_bad() {
  ShapeVisitor visitor;
  if (visits_shape(&visitor)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Leaf;

struct Tree {
  virtual Leaf* asLeaf() { return nullptr; }
};

// no class overrides [asLeaf()], so its body is still used
int no_override_unknown_receiver_ok(Tree* tree) {
  if (tree->asLeaf() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

// [Widget] overrides [asWidget()] in another file, unseen here
int FN_downcast_override_in_other_file_bad(Component* component) {
  if (component->asWidget() == nullptr) {
    return -1;
  }
  int* p = nullptr;
  return *p;
}

// in each pair below, the [_bad] test checks the value the override returns
// and the [_ok] test checks the opposite, so that both a missing and a wrong
// resolution show

struct Meter {
  virtual int read() { return 1; }
};

struct SevenMeter : Meter {
  int read() override { return 7; }
};

int stack_object_through_base_with_body_bad() {
  SevenMeter meter;
  Meter* pointer = &meter;
  Meter& reference = meter;
  if (pointer->read() == 7 && reference.read() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int stack_object_through_base_with_body_ok() {
  SevenMeter meter;
  Meter* pointer = &meter;
  Meter& reference = meter;
  if (pointer->read() != 7 || reference.read() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Counter {
  virtual ~Counter() {}
  virtual int count() = 0;
};

struct SevenCounter : Counter {
  int count() override { return 7; }
};

int direct_call_on_pure_override_bad() {
  SevenCounter counter;
  if (counter.count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int direct_call_on_pure_override_ok() {
  SevenCounter counter;
  if (counter.count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int heap_object_through_pure_base_bad() {
  Counter* counter = new SevenCounter();
  int n = counter->count();
  delete counter;
  if (n == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int heap_object_through_pure_base_ok() {
  Counter* counter = new SevenCounter();
  int n = counter->count();
  delete counter;
  if (n != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int stack_object_through_pure_base_bad() {
  SevenCounter counter;
  Counter* pointer = &counter;
  Counter& reference = counter;
  if (pointer->count() == 7 && reference.count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int stack_object_through_pure_base_ok() {
  SevenCounter counter;
  Counter* pointer = &counter;
  Counter& reference = counter;
  if (pointer->count() != 7 || reference.count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool counts_seven(Counter* counter) { return counter->count() == 7; }

bool counts_seven_by_reference(Counter& counter) {
  return counter.count() == 7;
}

int stack_object_passed_as_pure_base_bad() {
  SevenCounter counter;
  if (counts_seven(&counter) && counts_seven_by_reference(counter)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int stack_object_passed_as_pure_base_ok() {
  SevenCounter counter;
  if (!counts_seven(&counter) || !counts_seven_by_reference(counter)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the dynamic type of the receiver is unknown, so both results are possible
int unknown_pure_receiver_equal_bad(Counter* counter) {
  if (counter->count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int unknown_pure_receiver_not_equal_bad(Counter* counter) {
  if (counter->count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

Counter& unknown_counter();

int unknown_result_reference_equal_bad() {
  Counter& counter = unknown_counter();
  if (counter.count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int unknown_result_reference_not_equal_bad() {
  Counter& counter = unknown_counter();
  if (counter.count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void unknown_counter_out(Counter** counter);

int unknown_out_param_equal_bad() {
  Counter* counter = nullptr;
  unknown_counter_out(&counter);
  if (counter->count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int unknown_out_param_not_equal_bad() {
  Counter* counter = nullptr;
  unknown_counter_out(&counter);
  if (counter->count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

SevenCounter make_seven_counter() { return SevenCounter(); }

int by_value_factory_equal_bad() {
  SevenCounter counter = make_seven_counter();
  Counter* pointer = &counter;
  if (pointer->count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// since C++17 no constructor of [counter] runs here, the factory builds it in
// place, so its type is not recorded and the call through [pointer] is unknown
// (with C++11 the frontend keeps the elidable call to the move constructor, so
// the test is silent)
int FP_by_value_factory_not_equal_ok() {
  SevenCounter counter = make_seven_counter();
  Counter* pointer = &counter;
  if (pointer->count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the type is recorded at the call to the constructor, even one without a body
struct DeclaredCounter : Counter {
  DeclaredCounter();
  int count() override { return 7; }
};

int declared_constructor_equal_bad() {
  DeclaredCounter counter;
  Counter* pointer = &counter;
  if (pointer->count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int declared_constructor_not_equal_ok() {
  DeclaredCounter counter;
  Counter* pointer = &counter;
  if (pointer->count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// an object built by a constructor inherited from its base has the type of the
// derived class
struct ValueCounter {
  explicit ValueCounter(int value) : value(value) {}
  virtual ~ValueCounter() {}
  virtual int count() = 0;
  int value;
};

struct InheritingCounter : ValueCounter {
  using ValueCounter::ValueCounter;
  int count() override { return 7; }
};

int inheriting_constructor_equal_bad() {
  InheritingCounter counter(3);
  ValueCounter* pointer = &counter;
  if (pointer->count() == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int inheriting_constructor_not_equal_ok() {
  InheritingCounter counter(3);
  ValueCounter* pointer = &counter;
  if (pointer->count() != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace dynamic_dispatch
