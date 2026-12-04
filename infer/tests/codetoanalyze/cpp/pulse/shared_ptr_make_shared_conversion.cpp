/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <string>
#include <type_traits>

// std::make_shared forwards its arguments, and the compiler may convert one
// of them to initialise the constructor's parameter. The constructor must
// still run, so that the members it sets are known afterwards.
namespace shared_ptr_make_shared_conversion {

char log_failure(const char* tag) { return *tag; }

// stands for an assertion whose failure path dereferences a null pointer
void check_not_null(int* const* p) {
  if (*p == nullptr) {
    log_failure(nullptr);
  }
}

struct Name {
  int n;
};

struct Id {
  Id(const Name& name) : n_(name.n) {} // converting constructor
  int n_;
};

struct FromId {
  FromId(const Id& id, int* p) : p_(p) {}
  int* p_;
};

void user_defined_conversion_ok() {
  int x = 0;
  auto o = std::make_shared<FromId>(Name{1}, &x);
  check_not_null(&o->p_);
}

struct LeavesNull {
  LeavesNull(const Id& id) : p_(nullptr) {}
  int* p_;
};

void converted_argument_leaves_member_null_bad() {
  auto o = std::make_shared<LeavesNull>(Name{1});
  check_not_null(&o->p_);
}

struct FromLong {
  FromLong(long n, int* p) : p_(p) {}
  int* p_;
};

void arithmetic_conversion_ok() {
  int x = 0;
  auto o = std::make_shared<FromLong>(1, &x);
  check_not_null(&o->p_);
}

// the reference binds a temporary holding the converted value
struct FromLongReference {
  FromLongReference(const long& n) : n_(n) {}
  long n_;
};

int arithmetic_conversion_to_reference_ok() {
  auto o = std::make_shared<FromLongReference>(0);
  if (o->n_ != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int arithmetic_conversion_to_reference_keeps_value_bad() {
  auto o = std::make_shared<FromLongReference>(0);
  if (o->n_ == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct FromPointers {
  FromPointers(int* q, int* p) : q_(q), p_(p) {}
  int* q_;
  int* p_;
};

// std::nullptr_t is translated as int, which converts to no pointer, so the
// constructor is not chosen
void FP_nullptr_to_pointer_ok() {
  int x = 0;
  auto o = std::make_shared<FromPointers>(nullptr, &x);
  check_not_null(&o->p_);
}

void nullptr_to_pointer_stored_bad() {
  int x = 0;
  auto o = std::make_shared<FromPointers>(nullptr, &x);
  check_not_null(&o->q_);
}

struct FromName {
  FromName(const char* name, int* p) : p_(p) {}
  int* p_;
};

void array_to_pointer_ok() {
  int x = 0;
  auto o = std::make_shared<FromName>("name", &x);
  check_not_null(&o->p_);
}

struct FromString {
  FromString(const std::string& name, int* p) : p_(p) {}
  int* p_;
};

// the constructor of std::string that converts the literal is a template, which
// the model does not see, so the conversion is not reproduced
void FP_string_literal_to_string_ok() {
  int x = 0;
  auto o = std::make_shared<FromString>("name", &x);
  check_not_null(&o->p_);
}

struct Base {};
struct Derived : Base {};

struct FromBase {
  FromBase(Base* b, int* p) : p_(p) {}
  int* p_;
};

void null_derived_pointer_to_base_ok() {
  int x = 0;
  Derived* d = nullptr; // never dereferenced
  auto o = std::make_shared<FromBase>(d, &x);
  check_not_null(&o->p_);
}

// the copy constructor cannot take an int through a conversion
struct OneArgument {
  OneArgument(long n) : v_(1) {}
  OneArgument(const OneArgument& other) : v_(0) {}
  int v_;
};

int copy_constructor_not_taken_ok() {
  auto o = std::make_shared<OneArgument>(1);
  if (o->v_ != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Tag {
  Tag(int) {}
};

// C++ prefers the standard conversion to long over the user-defined one to Tag
struct TwoCandidates {
  TwoCandidates(long n, int* p) : p_(nullptr) {}
  TwoCandidates(Tag t, int* p) : p_(p) {}
  int* p_;
};

void standard_conversion_preferred_bad() {
  int x = 0;
  auto o = std::make_shared<TwoCandidates>(1, &x);
  check_not_null(&o->p_);
}

// the constructor C++ calls has a default argument; the other one must not
// be run in its place
struct DefaultArgument {
  DefaultArgument(const std::string& name, int* p) : p_(p) {}
  DefaultArgument(long n, int* p, bool flag = false) : p_(nullptr) {}
  int* p_;
};

void default_argument_bad() {
  int x = 0;
  auto o = std::make_shared<DefaultArgument>(1, &x);
  check_not_null(&o->p_);
}

struct ToInt {
  operator int() const { return 0; }
};

struct Unrelated {};

// the conversion function reaches the int overload; the other one is not viable
struct ConversionFunction {
  ConversionFunction(int, int* p) : p_(nullptr) {}
  ConversionFunction(const Unrelated&, int* p) : p_(p) {}
  int* p_;
};

void conversion_function_bad() {
  int x = 0;
  auto o = std::make_shared<ConversionFunction>(ToInt{}, &x);
  check_not_null(&o->p_);
}

struct ThrowingCandidate {
  ThrowingCandidate(int, int) {}
  ThrowingCandidate(const Unrelated&, int) { throw 1; }
};

int constructor_that_returns_bad() {
  auto o = std::make_shared<ThrowingCandidate>(ToInt{}, 1);
  int* p = nullptr;
  return *p;
}

struct VariadicCandidate {
  VariadicCandidate(int, int, ...) {}
  VariadicCandidate(const Unrelated&, int) { throw 1; }
};

int variadic_constructor_bad() {
  auto o = std::make_shared<VariadicCandidate>(ToInt{}, 1);
  int* p = nullptr;
  return *p;
}

struct FromChar {
  FromChar(unsigned char n, int* p) : p_(n == 0 ? nullptr : p) {}
  int* p_;
};

void narrowing_conversion_bad() {
  int x = 0;
  auto o = std::make_shared<FromChar>(256, &x); // 256 converts to 0
  check_not_null(&o->p_);
}

struct Box {
  int* p;
};

struct ClearsUnlessZero {
  ClearsUnlessZero(unsigned char n, Box& box) {
    if (n != 0) {
      box.p = nullptr;
    }
  }
};

int narrowing_conversion_ok() {
  int x = 0;
  Box box{&x};
  auto o = std::make_shared<ClearsUnlessZero>(256, box);
  return *box.p;
}

struct ClearsAboveOne {
  ClearsAboveOne(bool b, Box& box) {
    if (static_cast<int>(b) > 1) {
      box.p = nullptr;
    }
  }
};

int bool_conversion_ok() {
  int x = 0;
  Box box{&x};
  auto o = std::make_shared<ClearsAboveOne>(2, box); // 2 converts to true
  return *box.p;
}

struct Marker {};

struct ClearsOnConversion {
  Box& box;
  operator Marker() const {
    box.p = nullptr;
    return {};
  }
};

struct ThrowsUnlessCleared {
  explicit ThrowsUnlessCleared(const Marker&, Box& box) {
    if (box.p != nullptr) {
      throw 1;
    }
  }
};

// the conversion function clears the box before the constructor reads it
int conversion_function_effect_bad() {
  int x = 0;
  Box box{&x};
  auto o = std::make_shared<ThrowsUnlessCleared>(ClearsOnConversion{box}, box);
  int* p = nullptr;
  return *p;
}

struct Templated {
  template <typename T,
            typename = typename std::enable_if<std::is_same<T, ToInt>::value>::type>
  Templated(T&&, Box&) {}
  Templated(const Marker&, Box& box) { box.p = nullptr; }
};

int template_constructor_ok() {
  int x = 0;
  Box box{&x};
  auto o = std::make_shared<Templated>(ToInt{}, box);
  return *box.p;
}

} // namespace shared_ptr_make_shared_conversion
