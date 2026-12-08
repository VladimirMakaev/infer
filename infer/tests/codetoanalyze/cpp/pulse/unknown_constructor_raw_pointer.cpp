/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// also compiled with -std=c++11 by the pulse-11 case

namespace unknown_constructor_raw_pointer {

struct Task {
  virtual ~Task() {}
  virtual void run() = 0;
};

struct FnTask : Task {
  void (*f)();
  explicit FnTask(void (*f)()) : f(f) {}
  void run() override { f(); }
};

void work() {}

Task* make_task() { return new FnTask(&work); }

struct Counter {
  int n;
};

// none of these has a body in this translation unit
struct Registrar {
  explicit Registrar(Task* t);
};
struct NamedRegistrar {
  NamedRegistrar(const char* name, Task* t, int priority);
};
struct ConstRegistrar {
  explicit ConstRegistrar(const Task* t);
};
struct CounterUser {
  explicit CounterUser(Counter* c);
};
struct RefHolder {
  explicit RefHolder(Task& t);
};
void take(Task* t);

// A raw pointer to non-const handed to a constructor with no body may be
// adopted by it, as a registrar object that keeps it in a registry does: the
// same as when it is handed to a function with no body.
void unknown_constructor_ok() { Registrar r(make_task()); }

// the same shape as a global registrar, analyzed in the global's initializer
Registrar global_registrar(make_task());

void unknown_constructor_later_argument_ok() {
  NamedRegistrar r("task", make_task(), 1);
}

// A function with no body: unchanged.
void unknown_function_ok() { take(make_task()); }

// Only ownership moves: the contents are not havoc'd, so `c->n` is still 0
// after the call and the dereference below stays unreachable.
int transfer_keeps_contents_ok() {
  Counter* c = new Counter{0};
  CounterUser u(c);
  int* p = nullptr;
  if (c->n != 0) {
    return *p;
  }
  return 0;
}

// A pointer to const is a borrow as far as we can tell: still reported.
void const_pointer_to_unknown_constructor_bad() {
  ConstRegistrar r(make_task());
}

// Only raw pointers are adopted, not references: still reported.
void reference_to_unknown_constructor_bad() { RefHolder h(*make_task()); }

// ------------------------- true-positive controls -------------------------

// visible constructors that do not adopt the pointer
struct Dropper {
  explicit Dropper(Task* t) { (void)sizeof(t); }
};

void visible_constructor_drops_bad() { Dropper d(make_task()); }

struct Observer {
  explicit Observer(Task* t) : t(t) {}
  Task* t;
};

void visible_observer_bad() { Observer o(make_task()); }

// the pointer is not handed to anything
void plain_leak_bad() {
  Task* t = make_task();
  t->run();
}

// a visible constructor that keeps the pointer in a global: silent
Task* registry[4];
int registry_size;

struct Storer {
  explicit Storer(Task* t) { registry[registry_size++ & 3] = t; }
};

void visible_constructor_stores_ok() { Storer s(make_task()); }

// ------------------------- known false negative -------------------------

// The body of this constructor is not here; like [Observer] above it only keeps
// the pointer in the object, which dies at the end of the scope, so this is a
// real leak. It is no longer reported: from the call alone, borrowing and
// adopting a raw pointer look the same.
struct UnknownObserver {
  explicit UnknownObserver(Task* t);
  Task* t;
};

void FN_unknown_observer_leak_bad() { UnknownObserver o(make_task()); }

} // namespace unknown_constructor_raw_pointer
