/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#include <utility>

// A std::function or a lambda captured by value and called through the copy that the lambda
// holds. The fixtures use signatures of their own so that no other test instantiates them.
namespace value_captured_callable {

int g;
using Fn = std::function<void(short)>;

void call(const Fn& f) { f(0); }

int std_function_call_ok() {
  int* r = nullptr;
  Fn inner([&r](short) { r = &g; });
  auto outer = [inner] { inner(0); };
  outer();
  return *r;
}

int std_function_init_capture_call_ok() {
  int* r = nullptr;
  Fn inner([&r](short) { r = &g; });
  auto outer = [moved = std::move(inner)] { moved(0); };
  outer();
  return *r;
}

int std_function_passed_on_ok() {
  int* r = nullptr;
  Fn inner([&r](short) { r = &g; });
  auto outer = [inner] { call(inner); };
  outer();
  return *r;
}

int std_function_nested_ok() {
  int* r = nullptr;
  Fn inner([&r](short) { r = &g; });
  auto middle = [inner] { inner(0); };
  auto outer = [middle] { middle(); };
  outer();
  return *r;
}

int lambda_call_ok() {
  int* r = nullptr;
  auto inner = [&r](short) { r = &g; };
  auto outer = [inner] { inner(0); };
  outer();
  return *r;
}

// the capture is a copy: it keeps the callable it was given
int std_function_reassigned_after_capture_ok() {
  int* r = nullptr;
  int* other = nullptr;
  Fn inner([&r](short) { r = &g; });
  auto outer = [inner] { inner(0); };
  inner = [&other](short) { other = &g; };
  outer();
  return *r;
}

int std_function_reassigned_after_capture_bad() {
  int* r = nullptr;
  int* other = nullptr;
  Fn inner([&other](short) { other = &g; });
  auto outer = [inner] { inner(0); };
  inner = [&r](short) { r = &g; };
  outer();
  return *r;
}

int std_function_call_bad() {
  int* r = nullptr;
  int* other = nullptr;
  Fn inner([&other](short) { other = &g; });
  auto outer = [inner] { inner(0); };
  outer();
  return *r;
}

int std_function_writes_null_bad() {
  int x = 0;
  int* r = &x;
  Fn inner([&r](short) { r = nullptr; });
  auto outer = [inner] { inner(0); };
  outer();
  return *r;
}

int lambda_call_bad() {
  int* r = nullptr;
  int* other = nullptr;
  auto inner = [&other](short) { other = &g; };
  auto outer = [inner] { inner(0); };
  outer();
  return *r;
}

int std_function_use_after_delete_bad() {
  int* p = new int(1);
  Fn inner([p](short) { delete p; });
  auto outer = [inner] { inner(0); };
  outer();
  return *p;
}

int* global_of(short) { return &g; }

int* null_of(short) { return nullptr; }

int function_pointer_ok() {
  std::function<int*(short)> f(global_of);
  auto outer = [f] { return f(0); };
  return *outer();
}

int function_pointer_null_bad() {
  std::function<int*(short)> f(null_of);
  auto outer = [f] { return f(0); };
  return *outer();
}

// a function pointer captured by value is the callable itself, not an object holding one
int raw_function_pointer_ok() {
  int* (*f)(short) = global_of;
  auto outer = [f] { return f(0); };
  return *outer();
}

int raw_function_pointer_null_bad() {
  int* (*f)(short) = null_of;
  auto outer = [f] { return f(0); };
  return *outer();
}

// a reference variable captured by value holds a copy of the callable it refers to
int reference_variable_ok() {
  int* r = nullptr;
  Fn inner([&r](short) { r = &g; });
  const Fn& ref = inner;
  auto outer = [ref] { ref(0); };
  outer();
  return *r;
}

using MakePtr = std::function<int*(short)>;

int reference_variable_assigned_in_nested_copy_bad() {
  MakePtr f(null_of);
  MakePtr& ref = f;
  auto inner = [ref]() mutable { ref = global_of; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *f(0);
}

int reference_variable_assigned_in_nested_copy_ok() {
  MakePtr f(global_of);
  MakePtr& ref = f;
  auto inner = [ref]() mutable { ref = null_of; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *f(0);
}

struct Holder {
  int* p;
};

// a closure that captures another object by value is not copied: Pulse models it as before

int struct_reference_variable_written_in_nested_copy_bad() {
  Holder h{nullptr};
  Holder& ref = h;
  auto inner = [ref]() mutable { ref.p = &g; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *h.p;
}

int struct_reference_variable_written_in_nested_copy_ok() {
  Holder h{&g};
  Holder& ref = h;
  auto inner = [ref]() mutable { ref.p = nullptr; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *h.p;
}

// a lambda captured by value is a copy: what a call changes in its captures stays in the copy
int copy_assigns_its_own_capture_bad() {
  MakePtr f(null_of);
  auto inner = [f](bool assign) mutable {
    if (assign) {
      f = global_of;
    }
    return f(0);
  };
  auto outer = [inner]() mutable { inner(true); };
  outer();
  return *inner(false);
}

int copy_assigns_its_own_capture_ok() {
  MakePtr f(global_of);
  auto inner = [f](bool assign) mutable {
    if (assign) {
      f = null_of;
    }
    return f(0);
  };
  auto outer = [inner]() mutable { inner(true); };
  outer();
  return *inner(false);
}

int copy_keeps_its_capture_across_calls_bad() {
  MakePtr f(global_of);
  auto inner = [f](bool assign) mutable {
    if (assign) {
      f = null_of;
    }
    return f(0);
  };
  auto outer = [inner](bool assign) mutable { return inner(assign); };
  outer(true);
  return *outer(false);
}

int std_function_copy_assigns_its_own_capture_bad() {
  MakePtr leaf(null_of);
  std::function<int*(bool)> inner([leaf](bool assign) mutable {
    if (assign) {
      leaf = global_of;
    }
    return leaf(0);
  });
  auto outer = [inner] { inner(true); };
  outer();
  return *inner(false);
}

int std_function_copy_assigns_its_own_capture_ok() {
  MakePtr leaf(global_of);
  std::function<int*(bool)> inner([leaf](bool assign) mutable {
    if (assign) {
      leaf = null_of;
    }
    return leaf(0);
  });
  auto outer = [inner] { inner(true); };
  outer();
  return *inner(false);
}

int std_function_copy_keeps_its_capture_across_calls_bad() {
  MakePtr leaf(global_of);
  std::function<int*(bool)> inner([leaf](bool assign) mutable {
    if (assign) {
      leaf = null_of;
    }
    return leaf(0);
  });
  auto outer = [inner](bool assign) { return inner(assign); };
  outer(true);
  return *outer(false);
}

// a read of an object captured by value inside a callee still sees the caller's object
int read_member_of_copy(const Holder& h) {
  auto read = [h] { return *h.p; };
  return read();
}

int member_of_copied_parameter_bad() {
  Holder h{nullptr};
  return read_member_of_copy(h);
}

int member_of_copied_parameter_ok() {
  Holder h{&g};
  return read_member_of_copy(h);
}

int* call_copy_of(const MakePtr& f) {
  auto call = [f] { return f(0); };
  return call();
}

int copied_callable_parameter_bad() {
  MakePtr f(null_of);
  return *call_copy_of(f);
}

int copied_callable_parameter_ok() {
  MakePtr f(global_of);
  return *call_copy_of(f);
}

struct Task {
  MakePtr make;
};

int* call_member_of_copy(const Task& t) {
  auto call = [t] { return t.make(0); };
  return call();
}

int copied_member_callable_bad() {
  Task t{MakePtr(null_of)};
  return *call_member_of_copy(t);
}

int copied_member_callable_ok() {
  Task t{MakePtr(global_of)};
  return *call_member_of_copy(t);
}

int read_shared(const std::shared_ptr<int>& p) {
  auto read = [p] { return *p; };
  return read();
}

int library_object_of_parameter_bad() {
  std::shared_ptr<int> p;
  return read_shared(p);
}

int library_object_of_parameter_ok() {
  std::shared_ptr<int> p(new int(1));
  return read_shared(p);
}

// the callable is read from the object a reference variable designates when the closure is made
int std_function_reference_after_delete_bad() {
  auto* p = new MakePtr(global_of);
  MakePtr& ref = *p;
  delete p;
  auto call = [ref] { return ref(0); };
  return *call();
}

int std_function_reference_before_delete_ok() {
  auto* p = new MakePtr(global_of);
  MakePtr& ref = *p;
  auto call = [ref] { return ref(0); };
  delete p;
  return *call();
}

struct Box {
  int value;
};

int object_reference_after_delete_bad() {
  auto* p = new Box{42};
  Box& ref = *p;
  delete p;
  auto read = [ref] { return ref.value; };
  return read();
}

// The object a reference variable designates is not copied when a lambda captures the variable
// by value, so a later delete reaches the capture.
int FP_object_reference_before_delete_ok() {
  auto* p = new Box{42};
  Box& ref = *p;
  auto read = [ref] { return ref.value; };
  delete p;
  return read();
}

struct PointerArray {
  int* values[1];
};

int array_member_written_in_nested_copy_bad() {
  PointerArray original{{nullptr}};
  PointerArray& ref = original;
  auto inner = [ref]() mutable { ref.values[0] = &g; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *original.values[0];
}

int array_member_written_in_nested_copy_ok() {
  PointerArray original{{&g}};
  PointerArray& ref = original;
  auto inner = [ref]() mutable { ref.values[0] = nullptr; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *original.values[0];
}

// Writes through an object captured by value from a reference variable reach the original.
int FN_array_member_written_in_copy_bad() {
  PointerArray original{{nullptr}};
  PointerArray& ref = original;
  auto write = [ref]() mutable { ref.values[0] = &g; };
  write();
  return *original.values[0];
}

int FP_array_member_written_in_copy_ok() {
  PointerArray original{{&g}};
  PointerArray& ref = original;
  auto write = [ref]() mutable { ref.values[0] = nullptr; };
  write();
  return *original.values[0];
}

struct CopiedAsNonnull {
  int* p;
  CopiedAsNonnull() : p(nullptr) {}
  CopiedAsNonnull(const CopiedAsNonnull&) : p(&g) {}
};

int copy_constructor_in_nested_copy_ok() {
  CopiedAsNonnull original;
  CopiedAsNonnull& ref = original;
  auto inner = [ref] { return ref.p; };
  auto outer = [inner] { return inner(); };
  return *outer();
}

struct CopiedAsNull {
  int* p;
  CopiedAsNull() : p(&g) {}
  CopiedAsNull(const CopiedAsNull&) : p(nullptr) {}
};

// The copy constructor of an object captured by value is not modelled.
int FN_copy_constructor_in_nested_copy_bad() {
  CopiedAsNull original;
  CopiedAsNull& ref = original;
  auto inner = [ref] { return ref.p; };
  auto outer = [inner] { return inner(); };
  return *outer();
}

int library_object_reset_in_nested_copy_bad() {
  std::shared_ptr<int> original;
  std::shared_ptr<int>& ref = original;
  auto inner = [ref]() mutable { ref.reset(new int(1)); };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *original;
}

int library_object_reset_in_nested_copy_ok() {
  std::shared_ptr<int> original(new int(1));
  std::shared_ptr<int>& ref = original;
  auto inner = [ref]() mutable { ref.reset(); };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *original;
}

struct Leaf {
  int* p;
};
struct Level2 {
  Leaf leaf;
};
struct Level1 {
  Level2 sub;
};
struct Level0 {
  Level1 sub;
};

int deep_member_written_in_nested_copy_bad() {
  Level0 original{{{{nullptr}}}};
  Level0& ref = original;
  auto inner = [ref]() mutable { ref.sub.sub.leaf.p = &g; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *original.sub.sub.leaf.p;
}

int deep_member_written_in_nested_copy_ok() {
  Level0 original{{{{&g}}}};
  Level0& ref = original;
  auto inner = [ref]() mutable { ref.sub.sub.leaf.p = nullptr; };
  auto outer = [inner]() mutable { inner(); };
  outer();
  return *original.sub.sub.leaf.p;
}

// a closure captured through a reference variable to it, whose captures are not all modelled,
// keeps what Pulse saw through the reference
int struct_in_closure_of_reference_bad() {
  Holder h{nullptr};
  Holder& ref = h;
  auto inner = [ref] { return *ref.p; };
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(); };
  return outer();
}

int struct_in_closure_of_reference_ok() {
  Holder h{&g};
  Holder& ref = h;
  auto inner = [ref] { return *ref.p; };
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(); };
  return outer();
}

int struct_in_std_function_of_reference_bad() {
  Holder h{nullptr};
  Holder& ref = h;
  std::function<int(short)> inner([ref](short) { return *ref.p; });
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(0); };
  return outer();
}

int struct_in_std_function_of_reference_ok() {
  Holder h{&g};
  Holder& ref = h;
  std::function<int(short)> inner([ref](short) { return *ref.p; });
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(0); };
  return outer();
}

int deleted_member_in_closure_of_reference_bad() {
  Holder h{new int(1)};
  Holder& ref = h;
  auto inner = [ref] { return *ref.p; };
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(); };
  delete h.p;
  return outer();
}

int live_member_in_closure_of_reference_ok() {
  Holder h{new int(1)};
  Holder& ref = h;
  auto inner = [ref] { return *ref.p; };
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(); };
  int result = outer();
  delete h.p;
  return result;
}

int deleted_member_in_std_function_of_reference_bad() {
  Holder h{new int(1)};
  Holder& ref = h;
  std::function<int(short)> inner([ref](short) { return *ref.p; });
  auto& inner_ref = inner;
  auto outer = [inner_ref] { return inner_ref(0); };
  delete h.p;
  return outer();
}

// a closure is not copied, so no unknown value of its copy can take a branch that the copy
// constructor rules out
int copy_constructor_branch_in_nested_copy_ok() {
  CopiedAsNonnull original;
  CopiedAsNonnull& ref = original;
  int* q = &g;
  auto inner = [ref, &q] {
    if (ref.p == nullptr) {
      q = nullptr;
    }
  };
  auto outer = [inner] { inner(); };
  outer();
  return *q;
}

// calls through 4 and 5 layers of std::function captured by value change only the copy
int layered_copy_4_keeps_original_bad() {
  MakePtr pointer(null_of);
  std::function<int*(bool)> leaf([pointer](bool assign) mutable {
    if (assign) {
      pointer = global_of;
    }
    return pointer(0);
  });
  std::function<int*(bool)>& r0 = leaf;
  std::function<int*(bool)> f0([r0](bool assign) { return r0(assign); });
  std::function<int*(bool)>& r1 = f0;
  std::function<int*(bool)> f1([r1](bool assign) { return r1(assign); });
  std::function<int*(bool)>& r2 = f1;
  std::function<int*(bool)> f2([r2](bool assign) { return r2(assign); });
  std::function<int*(bool)>& r3 = f2;
  std::function<int*(bool)> f3([r3](bool assign) { return r3(assign); });
  auto outer = [f3] { f3(true); };
  outer();
  return *f3(false);
}

int layered_copy_4_keeps_original_ok() {
  MakePtr pointer(global_of);
  std::function<int*(bool)> leaf([pointer](bool assign) mutable {
    if (assign) {
      pointer = null_of;
    }
    return pointer(0);
  });
  std::function<int*(bool)>& r0 = leaf;
  std::function<int*(bool)> f0([r0](bool assign) { return r0(assign); });
  std::function<int*(bool)>& r1 = f0;
  std::function<int*(bool)> f1([r1](bool assign) { return r1(assign); });
  std::function<int*(bool)>& r2 = f1;
  std::function<int*(bool)> f2([r2](bool assign) { return r2(assign); });
  std::function<int*(bool)>& r3 = f2;
  std::function<int*(bool)> f3([r3](bool assign) { return r3(assign); });
  auto outer = [f3] { f3(true); };
  outer();
  return *f3(false);
}

int layered_copy_5_keeps_original_bad() {
  MakePtr pointer(null_of);
  std::function<int*(bool)> leaf([pointer](bool assign) mutable {
    if (assign) {
      pointer = global_of;
    }
    return pointer(0);
  });
  std::function<int*(bool)>& r0 = leaf;
  std::function<int*(bool)> f0([r0](bool assign) { return r0(assign); });
  std::function<int*(bool)>& r1 = f0;
  std::function<int*(bool)> f1([r1](bool assign) { return r1(assign); });
  std::function<int*(bool)>& r2 = f1;
  std::function<int*(bool)> f2([r2](bool assign) { return r2(assign); });
  std::function<int*(bool)>& r3 = f2;
  std::function<int*(bool)> f3([r3](bool assign) { return r3(assign); });
  std::function<int*(bool)>& r4 = f3;
  std::function<int*(bool)> f4([r4](bool assign) { return r4(assign); });
  auto outer = [f4] { f4(true); };
  outer();
  return *f4(false);
}

int layered_copy_5_keeps_original_ok() {
  MakePtr pointer(global_of);
  std::function<int*(bool)> leaf([pointer](bool assign) mutable {
    if (assign) {
      pointer = null_of;
    }
    return pointer(0);
  });
  std::function<int*(bool)>& r0 = leaf;
  std::function<int*(bool)> f0([r0](bool assign) { return r0(assign); });
  std::function<int*(bool)>& r1 = f0;
  std::function<int*(bool)> f1([r1](bool assign) { return r1(assign); });
  std::function<int*(bool)>& r2 = f1;
  std::function<int*(bool)> f2([r2](bool assign) { return r2(assign); });
  std::function<int*(bool)>& r3 = f2;
  std::function<int*(bool)> f3([r3](bool assign) { return r3(assign); });
  std::function<int*(bool)>& r4 = f3;
  std::function<int*(bool)> f4([r4](bool assign) { return r4(assign); });
  auto outer = [f4] { f4(true); };
  outer();
  return *f4(false);
}

// A copy of a std::function made inside a callee holds none of the captures of the caller's
// closure, so the write of the callable is lost.
int FP_copied_in_body_ok() {
  int* r = nullptr;
  Fn inner([&r](short) { r = &g; });
  auto outer = [inner] {
    Fn copy(inner);
    copy(0);
  };
  outer();
  return *r;
}

} // namespace value_captured_callable
