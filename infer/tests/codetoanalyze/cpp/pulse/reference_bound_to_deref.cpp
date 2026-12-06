/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <new>
#include <typeinfo>

// A reference bound to *p is the pointer p itself: binding it reads nothing.
// But binding a reference to *p already requires p to point to storage for an
// object, so a null or freed p is an error where the reference is bound,
// whatever the code that receives the reference does with it.
namespace reference_bound_to_deref {

struct Item {
  int value;
};

struct Derived : Item {};

Item g_items[2];
Derived g_derived;
int g_count;
bool g_enabled;

// defined in another translation unit
bool contains(int key);

// null when the key is absent, like a map lookup
Item* find_item() { return contains(1) ? &g_items[0] : nullptr; }

Derived* find_derived() { return contains(2) ? &g_derived : nullptr; }

// defined in another translation unit
void consume(const Item& item);

// reads the item only on some paths
void consume_if_enabled(const Item& item) {
  if (g_enabled) {
    g_count = item.value;
  }
}

// control: a read through the pointer was already reported
int arrow_read_bad() { return find_item()->value; }

void unknown_callee_bad() { consume(*find_item()); }

void conditional_callee_bad() { consume_if_enabled(*find_item()); }

void checked_ok() {
  if (Item* item = find_item()) {
    consume(*item);
  }
}

void nonnull_ok() { consume(*&g_items[1]); }

// &*p binds no reference
Item* address_of_deref_ok() { return &*find_item(); }

void local_reference_bad() {
  const Item& item = *find_item();
  consume(item);
}

struct Holder {
  const Item& item;
  explicit Holder(Item* p) : item(*p) {}
};

void member_reference_bad() {
  Holder holder(find_item());
  consume(holder.item);
}

struct Sink {
  explicit Sink(const Item& item);
  void take(const Item& item);
};

void method_argument_bad(Sink& sink) { sink.take(*find_item()); }

void constructor_argument_bad() { Sink sink(*find_item()); }

void base_reference_bad() { consume(*find_derived()); }

// only binds: the error is in the callers that pass null
void forward(Item* item) { consume(*item); }

void forward_null_bad() { forward(nullptr); }

void forward_nonnull_ok() { forward(&g_items[1]); }

// default arguments and default member initializers are evaluated where they
// are used: the call for an argument, the constructor for a member (the error
// in default_member_initializer_bad is reported in the implicit constructor of
// DefaultReference)
void take_default(const Item& item = *find_item());

void default_argument_bad() { take_default(); }

struct DefaultReference {
  const Item& item = *find_item();
};

void default_member_initializer_bad() {
  DefaultReference holder;
  consume(holder.item);
}

void comma_bad() { consume((contains(3), *find_item())); }

void explicit_cast_bad() { consume(static_cast<const Item&>(*find_item())); }

void consume_mutable(Item& item);

void const_cast_bad() {
  const Item* item = find_item();
  consume_mutable(const_cast<Item&>(*item));
}

// these builtins never evaluate their operand
int classify_type_ok() { return __builtin_classify_type(*find_item()); }

int constant_p_ok() { return __builtin_constant_p(*find_item()); }

int opaque_value();

// clang folds both conditions to false: the branches are dead
void constant_p_dead_branch_ok() {
  if (__builtin_constant_p(opaque_value())) {
    consume(*find_item());
  }
}

void classify_type_dead_branch_ok() {
  if (__builtin_classify_type(1) != 1) {
    consume(*find_item());
  }
}

void classify_type_live_branch_bad() {
  if (__builtin_classify_type(g_items) == 5) {
    consume(*find_item());
  }
}

void classify_type_void_dead_branch_ok() {
  if (__builtin_classify_type((void)0) != 0) {
    consume(*find_item());
  }
}

void classify_type_member_pointer_dead_branch_ok() {
  if (__builtin_classify_type(&Item::value) != 7) {
    consume(*find_item());
  }
}

// operands that are never evaluated have no side effects
void constant_p_short_circuit_bad() {
  if (__builtin_constant_p(0 && opaque_value())) {
    consume(*find_item());
  }
}

void constant_p_unevaluated_branch_ok() {
  if (!__builtin_constant_p(1 ? 7 : opaque_value())) {
    consume(*find_item());
  }
}

// clang folds this one to true: the branch is compiled at every level
void constant_p_folded_live_branch_bad() {
  if (__builtin_constant_p(42)) {
    consume(*find_item());
  }
}

// When clang cannot fold the value on the AST, the optimization level decides
// it: __builtin_constant_p(x) is 0 in this build, without optimization, so the
// branches below that need 0 run here, but it can be 1 with -O2, where they are
// not compiled (see optimize-macros). The analysis cannot tell the two builds
// apart, so it does not check a reference bound only for some value of such a
// builtin, nor one bound after a branch on such a value, which may have chosen
// the pointer. Reads that were already reported there still are.
void FN_constant_p_unfolded_branch_bad() {
  int x = 42;
  if (!__builtin_constant_p(x)) {
    consume(*find_item());
  }
}

int constant_p_unfolded_branch_read_bad() {
  int x = 42;
  if (!__builtin_constant_p(x)) {
    return find_item()->value;
  }
  return 0;
}

void FN_constant_p_early_return_bad(int n) {
  if (__builtin_constant_p(n)) {
    return;
  }
  consume(*find_item());
}

void FN_constant_p_stored_bad() {
  int x = 42;
  const bool folded = __builtin_constant_p(x);
  if (!folded) {
    consume(*find_item());
  }
}

bool is_constant(int n) { return __builtin_constant_p(n); }

void FN_constant_p_in_callee_bad() {
  if (!is_constant(42)) {
    consume(*find_item());
  }
}

void FN_object_size_unknown_bad(Item* items) {
  if (__builtin_object_size(items, 0) == static_cast<decltype(sizeof 0)>(-1)) {
    consume(*find_item());
  }
}

void FN_constant_p_unfolded_branch_in_callee_bad() {
  int x = 42;
  if (!__builtin_constant_p(x)) {
    forward(nullptr);
  }
}

// the value may also choose the pointer that is bound after the branch
void FN_pointer_chosen_by_constant_p_bad() {
  Item* item = nullptr;
  int x = 42;
  if (__builtin_constant_p(x)) {
    item = &g_items[0];
  }
  consume(*item);
}

void FN_binding_after_branch_on_constant_p_bad(int n) {
  if (__builtin_constant_p(n)) {
    g_count = 1;
  }
  consume(*find_item());
}

// a binding before any branch on the value is checked
int binding_before_constant_p_bad(int n) {
  consume(*find_item());
  return __builtin_constant_p(n);
}

void binding_after_ignored_constant_p_bad(int n) {
  (void)__builtin_constant_p(n);
  consume(*find_item());
}

void constant_p_folded_branch_in_callee_bad() {
  if (__builtin_constant_p(42)) {
    forward(nullptr);
  }
}

// false in code that runs, which is not constant evaluated
void constant_evaluation_branch_ok() {
  if (__builtin_is_constant_evaluated()) {
    consume(*find_item());
  }
}

// typeid evaluates its operand only for a glvalue of polymorphic class type
void consume_int(const int& value);

struct Polymorphic {
  virtual ~Polymorphic() {}
};

Polymorphic g_polymorphic;

void unevaluated_typeid_ok() {
  const int* p = nullptr;
  (void)typeid((consume_int(*p), 1));
}

void evaluated_typeid_bad() {
  const int* p = nullptr;
  (void)typeid((consume_int(*p), g_polymorphic));
}

template <unsigned N>
struct DeepDerived : DeepDerived<N - 1> {};

template <>
struct DeepDerived<0> {
  virtual ~DeepDerived() {}
};

void deep_derived_typeid_bad(DeepDerived<65>& object) {
  const int* p = nullptr;
  (void)typeid((consume_int(*p), object));
}

// the reference is bound before the temporary frees the pointer
struct Owner {
  int* ptr;
  explicit Owner(int* p) : ptr(p) {}
  ~Owner() { std::free(ptr); }
  const int* get() const { return ptr; }
};

void bind_before_cleanup_ok() {
  int* p = static_cast<int*>(std::malloc(sizeof(int)));
  if (p) {
    const int& ref = *Owner(p).get();
  }
}

int bind_before_cleanup_then_null_bad() {
  int* p = static_cast<int*>(std::malloc(sizeof(int)));
  if (!p) {
    return 0;
  }
  const int& ref = *Owner(p).get();
  const int* q = nullptr;
  return *q;
}

void bind_before_cleanup_argument_ok() {
  int* p = static_cast<int*>(std::malloc(sizeof(int)));
  if (p) {
    consume_int(*Owner(p).get());
  }
}

// a default member initializer with a temporary, reported in the implicit
// constructor that evaluates it
struct DefaultFromTemporary {
  const int& ref = *Owner(nullptr).get();
};

void default_member_from_temporary() { DefaultFromTemporary holder; }

int read_after_cleanup_bad() {
  int* p = static_cast<int*>(std::malloc(sizeof(int)));
  if (!p) {
    return 0;
  }
  *p = 1;
  const int& ref = *Owner(p).get();
  return ref;
}

// binding needs storage, not an initialized value: the callee writes it
void fill(int& out);

int out_parameter_ok() {
  int n;
  int* p = &n;
  fill(*p);
  return n;
}

int read_value(const int& value) { return value; }

int uninitialized_read_bad() {
  int n;
  int* p = &n;
  return read_value(*p);
}

// binding needs storage, not a live object: after the object is destroyed in
// place, its storage can be handed on to build another one there
void* storage_of(const Item& item) { return const_cast<Item*>(&item); }

int reuse_destroyed_storage_ok() {
  alignas(Item) unsigned char storage[sizeof(Item)];
  Item* p = new (storage) Item{1};
  p->~Item();
  Item* q = new (storage_of(*p)) Item{2};
  return q->value;
}

int read_item(const Item& item) { return item.value; }

int read_destroyed_through_callee_bad() {
  alignas(Item) unsigned char storage[sizeof(Item)];
  Item* p = new (storage) Item{1};
  p->~Item();
  return read_item(*p);
}

void bind_destroyed_then_null_bad() {
  alignas(Item) unsigned char storage[sizeof(Item)];
  Item* p = new (storage) Item{1};
  p->~Item();
  new (storage_of(*p)) Item{2};
  int* none = nullptr;
  g_count = *none;
}

void deleted_storage_bad() {
  Item* p = new Item{1};
  delete p;
  consume(*p);
}

// converting to a virtual base reads the object, so that needs a live one
struct VirtualBase {
  int base;
};

struct WithVirtualBase : virtual VirtualBase {
  int own;
};

void consume_virtual_base(const VirtualBase& base);

void virtual_base_of_destroyed_bad() {
  alignas(WithVirtualBase) unsigned char storage[sizeof(WithVirtualBase)];
  WithVirtualBase* p = new (storage) WithVirtualBase();
  p->~WithVirtualBase();
  consume_virtual_base(*p);
}

void base_of_destroyed_ok() {
  alignas(Derived) unsigned char storage[sizeof(Derived)];
  Derived* p = new (storage) Derived();
  p->~Derived();
  consume(*p);
}

struct Node {
  void pass_self_ok() const;
};

void use_node(const Node& node);

void Node::pass_self_ok() const { use_node(*this); }

} // namespace reference_bound_to_deref
