/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>

// A function without a body that gets a small handle object by value can write through the
// handle's pointer fields: the copy of a trivially copyable object points where the original does.

char* __infer_taint_source();
void __infer_taint_sink(const char*);

namespace unknown_call_by_value_handle {

struct Handle {
  const void* desc;
  int* target;
};

struct ConstHandle {
  const int* target;
};

struct RefHandle {
  int& target;
};

struct Outer {
  int tag;
  Handle inner;
};

// the user copy constructor makes it not trivially copyable: what the callee's copy points to is
// up to that constructor
struct CopyingHandle {
  int* target;
  explicit CopyingHandle(int* t) : target(t) {}
  CopyingHandle(const CopyingHandle& other) : target(other.target) {}
};

void write_through(Handle h); // no body
void write_through_const(ConstHandle h); // no body
void write_through_ref(RefHandle h); // no body
void write_through_outer(Outer o); // no body
void write_through_copying(CopyingHandle h); // no body
void write_through_const_ref(const Handle& h); // no body
void write_through_ptr(Handle* h); // no body

void by_value_handle_pointee_may_be_written_bad() {
  int x = 0;
  Handle h{nullptr, &x};
  write_through(h);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void by_value_handle_const_pointee_not_written_ok() {
  int x = 0;
  ConstHandle h{&x};
  write_through_const(h);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void by_value_handle_reference_field_may_be_written_bad() {
  int x = 0;
  RefHandle h{x};
  write_through_ref(h);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void by_value_nested_handle_pointee_may_be_written_bad() {
  int x = 0;
  Outer o{1, {nullptr, &x}};
  write_through_outer(o);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// the copy itself is not the caller's object: its own fields are not written
void by_value_handle_itself_not_written_ok() {
  int x = 0;
  Handle h{nullptr, &x};
  write_through(h);
  if (h.target != &x) {
    int* p = nullptr;
    *p = 1;
  }
}

// a pointer to the handle: the callee can write both the handle and its pointee (control)
void handle_pointer_pointee_may_be_written_bad() {
  int x = 0;
  Handle h{nullptr, &x};
  write_through_ptr(&h);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: the pointees of a handle that is not trivially copyable are left alone, as its copy
// constructor need not share them; this argument is built in place and does point to x
void FN_by_value_copying_handle_pointee_may_be_written_bad() {
  int x = 0;
  write_through_copying(CopyingHandle(&x));
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: nothing reachable from an argument passed by const reference is havoc'd, though the callee
// can write through the handle's non-const pointer
void FN_const_ref_handle_pointee_may_be_written_bad() {
  int x = 0;
  Handle h{nullptr, &x};
  write_through_const_ref(h);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// A handle to a bridge that points to a const object: the callee can repoint the bridge, but it
// cannot write the const object, only what that object points to through a non-const pointer.
struct Frozen {
  int* p;
  int value;
};

struct Bridge {
  const Frozen* frozen;
};

struct BridgeView {
  Bridge* bridge;
};

void write_through_bridge(BridgeView v); // no body

void forward_bridge(BridgeView v) { write_through_bridge(v); }

int read_after_bridge(BridgeView v) {
  write_through_bridge(v);
  return v.bridge->frozen->value;
}

void const_object_behind_bridge_kept_bad() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  write_through_bridge(BridgeView{&b});
  *frozen.p = 1;
}

void const_object_behind_bridge_value_kept_ok() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  write_through_bridge(BridgeView{&b});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void const_object_behind_forwarded_bridge_kept_bad() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  forward_bridge(BridgeView{&b});
  *frozen.p = 1;
}

void const_object_behind_forwarded_bridge_value_kept_ok() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  forward_bridge(BridgeView{&b});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// the callee of the forwarder reads the const object after the unknown call
void const_object_read_after_forwarded_bridge_kept_ok() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  read_after_bridge(BridgeView{&b});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void pointee_of_const_object_behind_bridge_may_be_written_bad() {
  int x = 0;
  const Frozen frozen{&x, 0};
  Bridge b{&frozen};
  write_through_bridge(BridgeView{&b});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void pointee_of_const_object_behind_forwarded_bridge_may_be_written_bad() {
  int x = 0;
  const Frozen frozen{&x, 0};
  Bridge b{&frozen};
  forward_bridge(BridgeView{&b});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// the const object keeps its tainted pointer
struct FrozenTaint {
  const char* p;
};

struct TaintBridge {
  const FrozenTaint* frozen;
};

struct TaintView {
  TaintBridge* bridge;
};

void write_through_taint_bridge(TaintView v); // no body

void const_object_behind_bridge_keeps_taint_bad() {
  const FrozenTaint frozen{__infer_taint_source()};
  TaintBridge b{&frozen};
  write_through_taint_bridge(TaintView{&b});
  __infer_taint_sink(frozen.p);
}

// the same object behind a pointer to non-const can be written
struct MutableBridge {
  Frozen* frozen;
};

struct MutableBridgeView {
  MutableBridge* bridge;
};

void write_through_mutable_bridge(MutableBridgeView v); // no body

void forward_mutable_bridge(MutableBridgeView v) { write_through_mutable_bridge(v); }

void object_behind_mutable_bridge_may_be_written_bad() {
  Frozen object{nullptr, 0};
  MutableBridge b{&object};
  write_through_mutable_bridge(MutableBridgeView{&b});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void object_behind_forwarded_mutable_bridge_may_be_written_bad() {
  Frozen object{nullptr, 0};
  MutableBridge b{&object};
  forward_mutable_bridge(MutableBridgeView{&b});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// An unknown call that gets the bridge or the object as a plain pointer can write the object: an
// effect through the by-value view on the same bridge, before or after it, does not narrow that.
void write_bridge(Bridge* b); // no body
void write_frozen(Frozen* f); // no body

void generic_then_typed_on_bridge(Bridge* b) {
  write_bridge(b);
  write_through_bridge(BridgeView{b});
}

void typed_then_generic_on_bridge(Bridge* b) {
  write_through_bridge(BridgeView{b});
  write_bridge(b);
}

void generic_then_typed_below_bridge(Bridge* b) {
  write_frozen(const_cast<Frozen*>(b->frozen));
  write_through_bridge(BridgeView{b});
}

// the object is first read after the typed effect
void typed_then_generic_below_bridge(Bridge* b) {
  write_through_bridge(BridgeView{b});
  write_frozen(const_cast<Frozen*>(b->frozen));
}

void typed_and_generic_on_two_bridges(Bridge* typed, Bridge* generic) {
  write_through_bridge(BridgeView{typed});
  write_bridge(generic);
}

void generic_then_typed_on_bridge_two_levels(Bridge* b) {
  generic_then_typed_on_bridge(b);
}

void generic_then_typed_on_same_bridge_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  generic_then_typed_on_bridge(&b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void typed_then_generic_on_same_bridge_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  typed_then_generic_on_bridge(&b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void generic_then_typed_below_bridge_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  generic_then_typed_below_bridge(&b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void typed_then_generic_below_bridge_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  typed_then_generic_below_bridge(&b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void typed_and_generic_on_aliased_bridges_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  typed_and_generic_on_two_bridges(&b, &b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void generic_then_typed_on_same_bridge_directly_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  write_bridge(&b);
  write_through_bridge(BridgeView{&b});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// the view call may leave the bridge's pointer alone, so the plain pointer call can still reach
// the object
void typed_then_generic_on_same_bridge_directly_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  write_through_bridge(BridgeView{&b});
  write_bridge(&b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// a callee that leaves the bridge alone leaves it pointing at the null member
void null_member_behind_bridge_after_view_call_bad() {
  const Frozen none{nullptr, 0};
  Bridge b{&none};
  write_through_bridge(BridgeView{&b});
  *b.frozen->p = 1;
}

// one call gets both the view and a plain pointer to the same bridge, in either order
void write_through_view_and_bridge(BridgeView v, Bridge* b); // no body
void write_through_bridge_and_view(Bridge* b, BridgeView v); // no body

void view_first_in_one_call_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  write_through_view_and_bridge(BridgeView{&b}, &b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void pointer_first_in_one_call_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  write_through_bridge_and_view(&b, BridgeView{&b});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// a void* alias of the bridge says nothing about its type, and the const object stays const
struct TypedThenErased {
  Bridge* typed;
  void* erased;
};

struct ErasedThenTyped {
  void* erased;
  Bridge* typed;
};

struct TypedThenErasedView {
  TypedThenErased* both;
};

struct ErasedThenTypedView {
  ErasedThenTyped* both;
};

void inspect(TypedThenErasedView v); // no body
void inspect(ErasedThenTypedView v); // no body
void inspect(TypedThenErased roots); // no body

void typed_alias_first_kept_ok() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  TypedThenErased both{&b, &b};
  inspect(TypedThenErasedView{&both});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void erased_alias_first_kept_ok() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  ErasedThenTyped both{&b, &b};
  inspect(ErasedThenTypedView{&both});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void typed_and_erased_roots_kept_ok() {
  const Frozen frozen{nullptr, 0};
  Bridge b{&frozen};
  inspect(TypedThenErased{&b, &b});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// an object declared const cannot change, even when a handle reaches it through void*
struct ErasedHandle {
  void* target;
};

void write_through_erased(ErasedHandle h); // no body

void const_object_behind_erased_pointer_kept_ok() {
  const Frozen frozen{nullptr, 0};
  write_through_erased(ErasedHandle{const_cast<Frozen*>(&frozen)});
  if (frozen.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void object_behind_erased_pointer_may_be_written_bad() {
  Frozen object{nullptr, 0};
  write_through_erased(ErasedHandle{&object});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void generic_then_typed_on_same_bridge_two_levels_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  generic_then_typed_on_bridge_two_levels(&b);
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// the elements of an array member of a const object are read-only too, but not what they point to
struct FrozenArray {
  int* values[2];
  int flags[2];
};

struct ArrayBridge {
  const FrozenArray* frozen;
};

struct ArrayBridgeView {
  ArrayBridge* bridge;
};

void write_through_array_bridge(ArrayBridgeView v); // no body

void forward_array_bridge(ArrayBridgeView v) { write_through_array_bridge(v); }

void const_array_element_behind_bridge_kept_bad() {
  const FrozenArray frozen{{nullptr, nullptr}, {0, 0}};
  ArrayBridge b{&frozen};
  write_through_array_bridge(ArrayBridgeView{&b});
  *frozen.values[0] = 1;
}

void const_array_element_behind_bridge_value_kept_ok() {
  const FrozenArray frozen{{nullptr, nullptr}, {0, 0}};
  ArrayBridge b{&frozen};
  write_through_array_bridge(ArrayBridgeView{&b});
  if (frozen.flags[0] != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void const_array_element_behind_forwarded_bridge_kept_bad() {
  const FrozenArray frozen{{nullptr, nullptr}, {0, 0}};
  ArrayBridge b{&frozen};
  forward_array_bridge(ArrayBridgeView{&b});
  *frozen.values[0] = 1;
}

void const_array_element_behind_forwarded_bridge_value_kept_ok() {
  const FrozenArray frozen{{nullptr, nullptr}, {0, 0}};
  ArrayBridge b{&frozen};
  forward_array_bridge(ArrayBridgeView{&b});
  if (frozen.flags[0] != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void pointee_of_const_array_element_behind_bridge_may_be_written_bad() {
  int x = 0;
  const FrozenArray frozen{{&x, nullptr}, {0, 0}};
  ArrayBridge b{&frozen};
  write_through_array_bridge(ArrayBridgeView{&b});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: a pointer to const does not make the object const: the callee may cast const away and
// write this one
void FN_non_const_object_behind_bridge_may_be_written_bad() {
  Frozen object{nullptr, 0};
  Bridge b{&object};
  write_through_bridge(BridgeView{&b});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: a mutable member can be written through a pointer to const, and the type environment does
// not record mutable
struct WithMutable {
  mutable int value;
};

struct MutableMemberBridge {
  const WithMutable* object;
};

struct MutableMemberView {
  MutableMemberBridge* bridge;
};

void write_through_mutable_member(MutableMemberView v); // no body

void FN_mutable_member_behind_bridge_may_be_written_bad() {
  const WithMutable object{0};
  MutableMemberBridge b{&object};
  write_through_mutable_member(MutableMemberView{&b});
  if (object.value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: a pointer to a const pointer is not followed, though what it finally points to is writable
struct IndirectHandle {
  int* const* target;
};

void write_through_indirect(IndirectHandle h); // no body

void FN_by_value_indirect_handle_pointee_may_be_written_bad() {
  int x = 0;
  int* const p = &x;
  write_through_indirect(IndirectHandle{&p});
  if (x != 0) {
    int* q = nullptr;
    *q = 1;
  }
}

// FN: unions are not followed
union UnionHandle {
  int* target;
  long bits;
};

void write_through_union(UnionHandle h); // no body

void FN_by_value_union_handle_pointee_may_be_written_bad() {
  int x = 0;
  write_through_union(UnionHandle{&x});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: pointers in array members are not followed
struct ArrayHandle {
  int* targets[2];
};

void write_through_array(ArrayHandle h); // no body

void FN_by_value_array_handle_pointee_may_be_written_bad() {
  int x = 0;
  write_through_array(ArrayHandle{{&x, nullptr}});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: members of class type are followed two levels down only
struct Nested1 {
  Handle h;
};

struct Nested2 {
  Nested1 n;
};

struct Nested3 {
  Nested2 n;
};

void write_through_nested2(Nested2 n); // no body
void write_through_nested3(Nested3 n); // no body

void by_value_depth2_handle_pointee_may_be_written_bad() {
  int x = 0;
  write_through_nested2(Nested2{{{nullptr, &x}}});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void FN_by_value_depth3_handle_pointee_may_be_written_bad() {
  int x = 0;
  write_through_nested3(Nested3{{{{nullptr, &x}}}});
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// An object filled through a handle, then its strings copied into members
struct Message {
  std::string client;
  std::string instance;
};

bool fill(const char* body, Handle h); // no body: fills the Message h.target points to

template <typename T>
bool load(const char* body, T& out) {
  Handle h{nullptr, reinterpret_cast<int*>(&out)};
  return fill(body, h);
}

void consume(const Message& m); // no body

struct Session {
  bool received_ = false;
  std::string client_;
  std::string instance_;

  // both copies are unnecessary: msg is filled by load and never used afterwards
  void filled_through_by_value_handle_bad(const char* body) {
    if (received_) {
      return;
    }
    Message msg;
    if (!load(body, msg)) {
      return;
    }
    if (!msg.client.empty()) {
      client_ = msg.client;
    }
    instance_ = msg.instance;
    received_ = true;
  }

  // msg is used after the copy
  void filled_through_by_value_handle_then_used_ok(const char* body) {
    Message msg;
    if (!load(body, msg)) {
      return;
    }
    instance_ = msg.instance;
    consume(msg);
  }
};

} // namespace unknown_call_by_value_handle
