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

struct ShapeVisitor : Visitor {
  Shape shape;
  Shape* visit() override { return &shape; }
};

bool visits_shape(Visitor* visitor) { return visitor->visit() != nullptr; }

// the type of a local object is recorded also when the overridden method is pure virtual, so
// [visits_shape] is specialized for it
int visits_shape_stack_object_ok() {
  NullVisitor visitor;
  if (visits_shape(&visitor)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int visits_shape_stack_object_bad() {
  ShapeVisitor visitor;
  if (visits_shape(&visitor)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int visit_stack_object_reference_ok() {
  NullVisitor visitor;
  Visitor& base = visitor;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int visit_stack_object_reference_bad() {
  ShapeVisitor visitor;
  Visitor& base = visitor;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int visit_stack_object_pointer_ok() {
  NullVisitor visitor;
  Visitor* base = &visitor;
  if (base->visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// each path calls the override of the object [base] refers to on it
int visit_chosen_stack_object_bad(bool shape) {
  NullVisitor null_visitor;
  ShapeVisitor shape_visitor;
  Visitor& base = shape ? static_cast<Visitor&>(shape_visitor)
                        : static_cast<Visitor&>(null_visitor);
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int visit_stack_object_copy_ok() {
  NullVisitor visitor;
  NullVisitor copy = visitor;
  Visitor& base = copy;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct ConstVisitor {
  virtual Shape* visit() const = 0;
};

struct NullConstVisitor : ConstVisitor {
  Shape* visit() const override { return nullptr; }
};

int visit_const_temporary_ok() {
  const ConstVisitor& base = NullConstVisitor();
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct DepthVisitor : Visitor {
  explicit DepthVisitor(int depth) : depth(depth) {}
  int depth;
};

// the frontend calls the inheriting constructor of [NullDepthVisitor] on the local object
struct NullDepthVisitor : DepthVisitor {
  using DepthVisitor::DepthVisitor;
  Shape* visit() override { return nullptr; }
};

int visit_inherited_constructor_ok() {
  NullDepthVisitor visitor(3);
  Visitor& base = visitor;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Counter {
  virtual ~Counter() {}
  int count = 0;
};

struct CountingNullVisitor : Counter, Visitor {
  Shape* visit() override { return nullptr; }
};

int visit_second_base_ok() {
  CountingNullVisitor visitor;
  Visitor& base = visitor;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Pulse does not tell the two [Interface] subobjects of [Both] apart, so the type of a local
// object is not recorded when its class has two polymorphic bases and the calls stay unknown
namespace repeated_base {

struct Interface {
  virtual int value() = 0;
  virtual int* pointer() = 0;
};

struct Left : Interface {
  int value() override { return 0; }
  int* pointer() override { return nullptr; }
};

struct Right : Interface {
  int payload = 42;
  int value() override { return 1; }
  int* pointer() override { return &payload; }
};

struct Both : Left, Right {};

int calls_right_bad() {
  Both object;
  Interface& receiver = static_cast<Right&>(object);
  if (receiver.value() == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int calls_left_bad() {
  Both object;
  Interface& receiver = static_cast<Left&>(object);
  if (receiver.value() == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int dereferences_right_ok() {
  Both object;
  Interface& receiver = static_cast<Right&>(object);
  return *receiver.pointer();
}

struct LeftPart : Interface {
  int left = 0;
};

struct RightPart : Interface {
  int right = 0;
};

// [Unique] overrides the methods of both subobjects, but it has two polymorphic bases, so the type
// of the local object is not recorded and the call is unknown
// Revisit if Pulse tells base subobjects of the same class apart.
struct Unique : LeftPart, RightPart {
  int value() override { return 2; }
  int* pointer() override { return &right; }
};

int FP_calls_unique_override_ok() {
  Unique object;
  Interface& receiver = static_cast<RightPart&>(object);
  if (receiver.value() != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace repeated_base

// the two subobjects of [Part] in [Both] hold different payloads
namespace repeated_state {

struct Interface {
  virtual int value() = 0;
};

struct Part : Interface {
  explicit Part(int n) : payload(n) {}
  int payload;
  int value() override { return payload; }
};

struct Left : Part {
  Left() : Part(0) {}
};

struct Right : Part {
  Right() : Part(1) {}
};

struct Both : Left, Right {};

int left_value_bad() {
  Both object;
  Interface& receiver = static_cast<Left&>(object);
  if (receiver.value() == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int right_value_bad() {
  Both object;
  Interface& receiver = static_cast<Right&>(object);
  if (receiver.value() == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace repeated_state

// the overrides in [Both] override the methods of [First] and those of [Second], but their names
// only record those of [First]
namespace two_slots {

struct First {
  virtual int value() = 0;
  virtual int* pointer() = 0;
};

struct Second {
  virtual int value() = 0;
  virtual int* pointer() = 0;
};

struct Middle : Second {
  int value() override { return 0; }
  int* pointer() override { return nullptr; }
};

struct Both : First, Middle {
  int payload = 42;
  int value() override { return 1; }
  int* pointer() override { return &payload; }
};

int second_value_bad() {
  Both object;
  Second& receiver = object;
  if (receiver.value() == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int second_pointer_ok() {
  Both object;
  Second& receiver = object;
  return *receiver.pointer();
}

} // namespace two_slots

// as [two_slots], with the overridden methods of the second base in its own base
namespace two_roots {

struct RootX {
  virtual int* pointer() = 0;
  virtual int value() = 0;
};

struct RootY {
  virtual int* pointer() = 0;
  virtual int value() = 0;
};

struct Y : RootY {
  int* pointer() override { return nullptr; }
  int value() override { return 0; }
};

struct XY : RootX, Y {
  int payload = 9;
  int* pointer() override { return &payload; }
  int value() override { return 1; }
};

int through_second_root_ok() {
  XY object;
  RootY& receiver = object;
  return *receiver.pointer();
}

int through_second_root_bad() {
  XY object;
  RootY& receiver = object;
  if (receiver.value() == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace two_roots

struct LeafNullVisitor : NullVisitor {};

// [LeafNullVisitor] inherits [visit()] from [NullVisitor]
int visit_leaf_object_ok() {
  LeafNullVisitor visitor;
  Visitor& base = visitor;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct VisitorHolder {
  NullVisitor visitor;
};

// the constructor of a member object runs on a field, not on a local object, so its type is not
// recorded and the call to the pure virtual [visit()] is unknown
// Revisit if Pulse records the type of a member object when its constructor runs.
int FP_visit_member_object_ok() {
  VisitorHolder holder;
  Visitor& base = holder.visitor;
  if (base.visit() != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the constructor of an array element runs on the element, not on a local object, so its type is
// not recorded and the call to the pure virtual [visit()] is unknown
// Revisit if Pulse records the type of an array element when its constructor runs.
int FP_visit_array_element_ok() {
  NullVisitor visitors[2];
  Visitor& base = visitors[1];
  if (base.visit() != nullptr) {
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

} // namespace dynamic_dispatch
