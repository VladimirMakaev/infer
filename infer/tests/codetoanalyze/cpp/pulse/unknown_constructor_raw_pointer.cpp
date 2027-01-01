/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// also compiled with -std=c++11 by the pulse-11 case

#include <cstdio>
#include <vector>

// Calls to this constructor have no summary although its body is here: the
// test runs with --pulse-skip-procedures skip_procedures::
namespace skip_procedures {
struct RawPointerDropper {
  explicit RawPointerDropper(int* p) { (void)sizeof(p); }
  ~RawPointerDropper() {}
};
} // namespace skip_procedures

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

// None of the constructors below has a body in this translation unit.

// ------------------------- adopted by an owner -------------------------

// A raw pointer to non-const handed to a constructor with no body may be
// adopted by an object that outlives the caller when its class declares a
// destructor, where an object releases what it keeps: the same as when the
// pointer is handed to a function with no body.
struct Registrar {
  explicit Registrar(Task* t);
  ~Registrar();
};
struct NamedRegistrar {
  NamedRegistrar(const char* name, Task* t, int priority);
  ~NamedRegistrar();
};
struct CounterOwner {
  explicit CounterOwner(Counter* c);
  ~CounterOwner();
};
void take(Task* t);

// a global registrar, analyzed in the global's initializer
Registrar global_registrar(make_task());

NamedRegistrar global_named_registrar("task", make_task(), 1);

Registrar* heap_owner_ok() { return new Registrar(make_task()); }

Registrar* adopt(Task* t) { return new Registrar(t); }

Registrar* adopted_in_callee_ok() { return adopt(make_task()); }

// the owner is a member of the object that the outer constructor builds
struct Outer {
  Registrar registrar;
  explicit Outer(Task* t) : registrar(t) {}
};

void member_owner_ok() { Outer o(make_task()); }

// A function with no body: unchanged.
void unknown_function_ok() { take(make_task()); }

// Only ownership moves: the contents are not havoc'd, so `c->n` is still 0
// after the call and the dereference below stays unreachable.
CounterOwner* counter_owner;

int transfer_keeps_contents_ok() {
  Counter* c = new Counter{0};
  counter_owner = new CounterOwner(c);
  int* p = nullptr;
  if (c->n != 0) {
    return *p;
  }
  return 0;
}

// ------------------------- borrowed: still reported -------------------------

// An object that dies at the end of the caller's scope: an owner and an
// observer look the same, with or without a destructor.
struct UnknownObserver {
  explicit UnknownObserver(Task* t);
  Task* t;
};
struct ObserverWithDestructor {
  explicit ObserverWithDestructor(Task* t);
  ~ObserverWithDestructor();
  Task* t;
};

void unknown_observer_leak_bad() { UnknownObserver o(make_task()); }

void unknown_observer_with_destructor_leak_bad() {
  ObserverWithDestructor o(make_task());
}

struct Watcher {
  explicit Watcher(void* owner);
  ~Watcher();
};
struct Node {
  int v = 0;
  void attach() { Watcher w(this); }
};

void transitive_this_leak_bad() {
  Node* n = new Node;
  n->attach();
}

struct View {
  explicit View(char* buf);
  ~View();
};
void view_param(char* b) { View v(b); }

void transitive_param_leak_bad() {
  char* b = new char[16];
  view_param(b);
}

struct FileWatcher {
  explicit FileWatcher(std::FILE* f);
  ~FileWatcher();
};

void file_watcher_leak_bad() {
  std::FILE* f = std::fopen("watched.log", "w");
  if (f) {
    FileWatcher w(f);
  }
}

// No declared destructor: an implicit destructor never releases a raw pointer,
// so even an object that outlives the caller only observes it.
void heap_observer_without_destructor_leak_bad() {
  UnknownObserver* o = new UnknownObserver(make_task());
  delete o;
}

// A pointer to const is a borrow as far as we can tell, iterators included.
struct ConstRegistrar {
  explicit ConstRegistrar(const Task* t);
  ~ConstRegistrar();
};

ConstRegistrar* const_pointer_to_unknown_constructor_bad() {
  return new ConstRegistrar(make_task());
}

using Iter = std::vector<int>::iterator;
struct IteratorBorrower {
  explicit IteratorBorrower(const Iter* it);
  ~IteratorBorrower();
};

IteratorBorrower* const_iterator_pointer_bad() {
  const Iter* p = new Iter;
  return new IteratorBorrower(p);
}

// An object cannot adopt a local variable of the caller, nor, through it, what
// that variable owns.
struct BufferOwner {
  int* data;
};
struct BufferInspector {
  explicit BufferInspector(BufferOwner* borrowed);
  ~BufferInspector();
};

void borrowed_local_leak_bad() {
  BufferOwner owner{new int[4]};
  BufferInspector* inspect = new BufferInspector(&owner);
  delete inspect;
}

void inspect_owner(BufferOwner* o) { BufferInspector inspect(o); }

void borrowed_local_through_callee_leak_bad() {
  BufferOwner owner{new int[4]};
  inspect_owner(&owner);
}

// Only raw pointers are adopted, not references.
struct RefHolder {
  explicit RefHolder(Task& t);
  ~RefHolder();
};

RefHolder* reference_to_unknown_constructor_bad() {
  return new RefHolder(*make_task());
}

// A constructor whose body is here but has no summary is not guessed at.
skip_procedures::RawPointerDropper* skipped_visible_constructor_bad() {
  return new skip_procedures::RawPointerDropper(new int(42));
}

// ------------------------- true-positive controls -------------------------

// visible constructors that do not adopt the pointer
struct Dropper {
  explicit Dropper(Task* t) { (void)sizeof(t); }
  ~Dropper() {}
};

void visible_constructor_drops_bad() { Dropper d(make_task()); }

struct Observer {
  explicit Observer(Task* t) : t(t) {}
  ~Observer() {}
  Task* t;
};

void visible_observer_bad() {
  Observer* o = new Observer(make_task());
  delete o;
}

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

// ------------------------- known limitations -------------------------

// From the call alone, an owner and an observer whose class declares a
// destructor look the same when the object outlives the caller: this real
// leak is no longer reported.
void FN_heap_observer_with_destructor_leak_bad() {
  ObserverWithDestructor* o = new ObserverWithDestructor(make_task());
  delete o;
}

// The same inside a visible constructor, whose summary records the adoption
// by the member, although the outer object is a local variable here.
struct Panel {
  ObserverWithDestructor observer;
  explicit Panel(Task* t) : observer(t) {}
};

void FN_member_observer_with_destructor_leak_bad() { Panel p(make_task()); }

// An owner that dies at the end of the caller's scope is not assumed to adopt
// the pointer either: this is reported.
void FP_local_owner_ok() { Registrar r(make_task()); }

// A registrar without a declared destructor may still hand the pointer to a
// registry: it is treated as an observer, and this is reported.
struct RegistrarWithoutDestructor {
  explicit RegistrarWithoutDestructor(Task* t);
};

RegistrarWithoutDestructor FP_registrar_without_destructor_ok(make_task());

} // namespace unknown_constructor_raw_pointer
