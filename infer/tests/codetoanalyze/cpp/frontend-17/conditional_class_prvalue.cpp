/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace conditional_class_prvalue {

struct X {
  X();
  X(const X&);
  ~X();
  int f;
};

struct Trivial {
  int f;
};

struct B {
  B();
  B(const B&);
  ~B();
  operator bool() const;
};

void take_value(X x);
void take_trivial(Trivial t);
void take_b(B b);
X make();
B make_b();

// each branch constructs the parameter itself, which is destroyed once after
// the call
void copy_or_default(bool b, const X& x) { take_value(b ? x : X()); }

void functional_copy_or_default(bool b, const X& x) {
  take_value(b ? X(x) : X());
}

void call_or_default_nested(bool b1, bool b2, const X& x) {
  take_value(b1 ? x : b2 ? make() : X());
}

void copy_or_value_init_trivial(bool b, const Trivial& t) {
  take_trivial(b ? t : Trivial());
}

int member_of_conditional(bool b, const X& x) { return (b ? x : X()).f; }

void binary_conditional(const B& d) { take_b(make_b() ?: d); }

// whatever wraps the temporary that a branch constructs, that temporary is the
// result object, and it is destroyed as before
void static_cast_branches(bool b, const X& x) {
  take_value(b ? static_cast<X>(x) : static_cast<X>(make()));
}

void c_style_cast_branches(bool b, const X& x) { take_value(b ? (X)x : (X)x); }

void discarded(bool b, const X& x) { b ? static_cast<X>(x) : X(); }

void throw_branch(bool b, const X& x) { take_value(b ? throw 1 : X(x)); }

void binary_conditionals_in_branches(bool b, const B& d) {
  take_b(b ? (d ?: make_b()) : (d ?: make_b()));
}

// a destination to initialize: unchanged
void init_from_conditional(bool b, const X& x) { X y = b ? x : X(); }

// the temporary passed to the constructor of the result object is destroyed
// after the result object
struct Outer {
  explicit Outer(const X& inner);
  ~Outer();
};

void take_outer(Outer o);

void nested_temporaries(bool b, const X& x) {
  take_outer(b ? Outer(X(x)) : Outer(make()));
}

} // namespace conditional_class_prvalue
