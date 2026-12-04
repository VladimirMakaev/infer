/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// For a non-static member function, MEMBER_FUNCTION_POINTER metadata records
// which member function [&C::m] names; the value itself stays unknown. Static
// member functions, data members and null pointers keep their translation.

namespace member_function_pointer {

struct Base {
  int base_method();
  virtual int virtual_method();
};

struct Derived : Base {
  int field;
  int method();
  int const_method() const;
  int lvalue_method() &;
  int rvalue_method() &&;
  int overloaded(int);
  int overloaded(double);
  template <class T>
  int templated(T);
  int virtual_method() override;
  operator bool();
  static int static_method();
  bool operator==(const Derived&) const;
  int run_worker();
};

int free_function();

typedef int (Derived::*Method)();

struct Thread {
  Thread(...);
};

void sink(Method method);

void thread_argument(Derived* object) {
  Thread worker(&Derived::method, object);
}

void table_store(Derived* object) {
  Method table[] = {&Derived::method, &Derived::virtual_method};
  Thread worker(table[0], object);
}

void lambda_capture(Derived* object) {
  Method method = &Derived::method;
  auto callback = [method] { return method; };
  Thread worker(callback(), object);
}

void resolved_declarations() {
  int (Derived::*const_method)() const = &Derived::const_method;
  int (Derived::*lvalue_method)() & = &Derived::lvalue_method;
  int (Derived::*rvalue_method)() && = &Derived::rvalue_method;
  int (Derived::*overloaded_int)(int) = &Derived::overloaded;
  int (Derived::*overloaded_double)(double) =
      static_cast<int (Derived::*)(double)>(&Derived::overloaded);
  int (Derived::*templated_int)(int) = &Derived::templated<int>;
  int (Derived::*templated_char)(char) = &Derived::templated;
  bool (Derived::*conversion)() = &Derived::operator bool;
}

void virtual_and_inherited() {
  int (Base::*base_virtual)() = &Base::virtual_method;
  Method derived_virtual = &Derived::virtual_method;
  int (Base::*inherited)() = &Derived::base_method;
  Method converted = &Base::base_method;
}

void unchanged_values() {
  int (*static_address)() = &Derived::static_method;
  int (*static_decayed)() = Derived::static_method;
  int (*free_address)() = &free_function;
  int Derived::*data_member = &Derived::field;
  Method null_method = nullptr;
}

Method copies(bool condition) {
  Method chosen = condition ? &Derived::method : &Derived::virtual_method;
  Method copy = chosen;
  copy = &Derived::method;
  sink(&Derived::virtual_method);
  if (copy == &Derived::method) {
    return chosen;
  }
  return &Derived::method;
}

// the pointers to members are only compared: they do not leave the function
bool local_comparison() {
  Method method = &Derived::method;
  return method == &Derived::virtual_method;
}

template <Method M>
int call_template_argument(Derived& object) {
  return (object.*M)();
}

int calls(Derived& object, Derived* pointer, Method method) {
  int result = (object.*method)() + (pointer->*method)();
  result += (object.*(&Derived::method))();
  result += object.method() + pointer->method() + Derived::static_method();
  result += object.Base::virtual_method() + pointer->virtual_method();
  result += object == *pointer;
  return result + call_template_argument<&Derived::method>(object);
}

int Derived::run_worker() { return method() + (this->*(&Derived::method))(); }

// each discarded address has its own identifier, which the rewrite of the
// lambda copy below must not reuse for another value
void discarded_addresses_then_lambda_copy() {
  &Derived::method;
  &Derived::method;
  &Derived::method;
  &Derived::method;
  auto original = [] {};
  auto copy = original;
}

struct Annotated {
  __attribute__((annotate("__infer_replace_with_deref_first_arg")))
  void visit() {}
};

// the record names the member function, not the model that replaces its calls
void modelled_method_address(Annotated& receiver) {
  void (Annotated::*method)() = &Annotated::visit;
  receiver.visit();
}

struct Qualified {
  int get() &;
  int get() &&;
  int value();
  int value() const;
};

void same_spelling_overloads() {
  int (Qualified::*lvalue)() & = &Qualified::get;
  int (Qualified::*rvalue)() && = &Qualified::get;
  int (Qualified::*non_const)() = &Qualified::value;
  int (Qualified::*constant)() const = &Qualified::value;
}

// only one of the two formations, or of the two array elements, is passed on
bool separate_formations(Method unknown) {
  Method local = &Derived::method;
  sink(&Derived::virtual_method);
  return local == unknown;
}

bool separate_array_elements(Method unknown) {
  Method table[] = {&Derived::method, &Derived::virtual_method};
  sink(table[0]);
  return table[1] == unknown;
}

} // namespace member_function_pointer
