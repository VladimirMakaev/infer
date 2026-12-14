/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Models that run procedures no SIL call names (destructors through `delete`, constructors of
// contained objects, the callable of std::call_once, ...). These tests run under
// --debug-exceptions, where a model that runs a procedure its matcher does not declare fails the
// analysis: they pin the declarations of the models. The `_bad` tests check that a true positive
// found through such a procedure survives the check.

#include <algorithm>
#include <condition_variable>
#include <functional>
#include <memory>
#include <mutex>
#include <vector>
#if __cplusplus >= 201703L
#include <optional>
#endif

namespace model_declared_callees {

// non-trivial copy and destruction, so the models do run its constructors and destructor
struct Tracked {
  int* p;
  Tracked() : p(nullptr) {}
  explicit Tracked(int* q) : p(q) {}
  Tracked(const Tracked& other) : p(other.p) {}
  ~Tracked() { p = nullptr; }
};

struct TrackedDeleter {
  void operator()(Tracked* t) const { delete t; }
};

void delete_runs_destructor_ok() {
  int x = 0;
  Tracked* t = new Tracked(&x);
  delete t;
}

void delete_array_runs_destructors_ok() {
  Tracked* t = new Tracked[2];
  delete[] t;
}

void make_shared_runs_constructor_ok() {
  int x = 0;
  std::shared_ptr<Tracked> s = std::make_shared<Tracked>(&x);
  s.reset();
}

void unique_ptr_default_deleter_ok() {
  int x = 0;
  std::unique_ptr<Tracked> u(new Tracked(&x));
  u.reset(new Tracked(&x));
}

void unique_ptr_functor_deleter_ok() {
  int x = 0;
  std::unique_ptr<Tracked, TrackedDeleter> u(new Tracked(&x));
}

// the deleter's call operator is inherited: the model resolves it through the superclasses
struct DeleteBase {
  void operator()(int* p) const { delete p; }
};

struct DeleteDerived : DeleteBase {};

void unique_ptr_inherited_deleter_ok() {
  std::unique_ptr<int, DeleteDerived> owner(new int(7));
  owner.reset();
}

int unique_ptr_inherited_deleter_bad() {
  int* p = new int(7);
  std::unique_ptr<int, DeleteDerived> owner(p);
  owner.reset();
  return *p;
}

void vector_constructs_and_destroys_elements_ok() {
  int x = 0;
  std::vector<Tracked> v;
  v.reserve(1);
  v.push_back(Tracked(&x));
  v.emplace_back(&x);
  v.pop_back();
  v.clear();
}

int call_once_runs_lambda_ok() {
  static std::once_flag flag;
  static int x = 0;
  std::call_once(flag, [] { x = 1; });
  return x;
}

int function_runs_held_callable_ok() {
  int x = 0;
  std::function<void()> f = [&x] { x = 1; };
  f();
  return x;
}

bool find_if_runs_predicate_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  return std::find_if(v.begin(), v.end(), [](int i) { return i == 2; }) != v.end();
}

void wait_runs_predicate_ok(std::mutex& m,
                            std::condition_variable& cv,
                            const bool& ready) {
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [&ready] { return ready; });
}

#if __cplusplus >= 201703L
void optional_in_place_and_destructor_ok() {
  int x = 0;
  std::optional<Tracked> o(std::in_place, &x);
}

int* optional_copy_constructor_ok() {
  int x = 0;
  Tracked t(&x);
  std::optional<Tracked> o(t);
  t.p = nullptr;
  return t.p;
}

void optional_emplace_and_reset_ok() {
  int x = 0;
  std::optional<Tracked> o;
  o.emplace(&x);
  o.reset();
}
#endif

} // namespace model_declared_callees

// Pulse resolves a virtual call to the override before it selects a model; here the override has
// the nullable-return model of this suite (--pulse-model-return-nullable dangerous, which matches
// from the start of the procedure name, hence the global scope) and the base method has none. Under
// --debug-exceptions Pulse checks that the static query of the SIL call (to
// DeclaredCalleesVirtualBase::get) covers what that model runs.
struct DeclaredCalleesVirtualBase {
  virtual int* get() { return nullptr; }
};

struct dangerous_declared_callees_override : DeclaredCalleesVirtualBase {
  int value = 42;
  int* get() override { return &value; }
};

namespace model_declared_callees {

bool virtual_call_to_modelled_override_ok() {
  dangerous_declared_callees_override derived;
  DeclaredCalleesVirtualBase& receiver = derived;
  return receiver.get() != nullptr;
}

} // namespace model_declared_callees
