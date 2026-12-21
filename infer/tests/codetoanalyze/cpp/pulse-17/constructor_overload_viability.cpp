/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <optional>
#include <utility>
#include <vector>

// The constructor the std::optional and std::vector models run is the one C++
// overload resolution selects. Each class sets [marker] to 7 in the
// constructor C++ selects; a [_bad] test dereferences null when 7 is set, an
// [_ok] test when it is not.
namespace constructor_overload_viability {

struct CopyThenMove {
  int marker;
  CopyThenMove() : marker(1) {}
  CopyThenMove(const CopyThenMove&) : marker(0) {}
  CopyThenMove(CopyThenMove&&) : marker(7) {}
};

struct MoveThenCopy {
  int marker;
  MoveThenCopy() : marker(1) {}
  MoveThenCopy(MoveThenCopy&&) : marker(7) {}
  MoveThenCopy(const MoveThenCopy&) : marker(0) {}
};

int optional_emplace_rvalue_runs_move_constructor_bad() {
  CopyThenMove source;
  std::optional<CopyThenMove> o;
  o.emplace(std::move(source));
  if (o->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_emplace_rvalue_runs_move_constructor_ok() {
  CopyThenMove source;
  std::optional<CopyThenMove> o;
  o.emplace(std::move(source));
  if (o->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_emplace_rvalue_runs_move_constructor_reversed_bad() {
  MoveThenCopy source;
  std::optional<MoveThenCopy> o;
  o.emplace(std::move(source));
  if (o->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_emplace_rvalue_runs_move_constructor_reversed_ok() {
  MoveThenCopy source;
  std::optional<MoveThenCopy> o;
  o.emplace(std::move(source));
  if (o->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_construct_rvalue_runs_move_constructor_ok() {
  CopyThenMove source;
  std::optional<CopyThenMove> o(std::move(source));
  if (o->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_construct_lvalue_runs_copy_constructor_bad() {
  CopyThenMove source;
  std::optional<CopyThenMove> o(source);
  if (o->marker == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_unique_rvalue_runs_move_constructor_ok() {
  CopyThenMove source;
  auto p = std::make_unique<CopyThenMove>(std::move(source));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_unique_rvalue_runs_move_constructor_bad() {
  CopyThenMove source;
  auto p = std::make_unique<CopyThenMove>(std::move(source));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// both copy constructors and no move constructor: an rvalue binds only the
// const one
struct NonConstCopyFirst {
  int marker;
  NonConstCopyFirst() : marker(1) {}
  NonConstCopyFirst(NonConstCopyFirst&) : marker(5) {}
  NonConstCopyFirst(const NonConstCopyFirst&) : marker(0) {}
};

int optional_nonconst_copy_first_rvalue_ok() {
  NonConstCopyFirst source;
  std::optional<NonConstCopyFirst> o(std::move(source));
  if (o->marker != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a const rvalue runs the copy constructor
int optional_const_rvalue_runs_copy_constructor_ok() {
  const CopyThenMove source;
  std::optional<CopyThenMove> o(std::move(source));
  if (o->marker != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct Assigns {
  int marker;
  Assigns() : marker(1) {}
  Assigns(const Assigns&) : marker(0) {}
  Assigns(Assigns&&) : marker(7) {}
  Assigns& operator=(const Assigns&) {
    marker = 10;
    return *this;
  }
  Assigns& operator=(Assigns&&) {
    marker = 20;
    return *this;
  }
};

// an rvalue assigned into an empty optional move-constructs the payload
int optional_assign_rvalue_empty_ok() {
  Assigns source;
  std::optional<Assigns> o;
  o = std::move(source);
  if (o->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FP: over an engaged optional C++ move-assigns the payload, which is not
// modelled: the model runs the constructor it ran before overload resolution
int FP_optional_assign_rvalue_engaged_ok() {
  Assigns first;
  Assigns source;
  std::optional<Assigns> o(first);
  o = std::move(source);
  if (o->marker != 20) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// that constructor, the first matching one, is the copy constructor here,
// which sets the marker as the move assignment does
struct AssignsAsCopy {
  int marker;
  AssignsAsCopy() : marker(0) {}
  AssignsAsCopy(const AssignsAsCopy&) : marker(7) {}
  AssignsAsCopy(AssignsAsCopy&&) : marker(1) {}
  AssignsAsCopy& operator=(AssignsAsCopy&&) {
    marker = 7;
    return *this;
  }
};

int optional_assign_rvalue_engaged_bad() {
  AssignsAsCopy initial;
  AssignsAsCopy source;
  std::optional<AssignsAsCopy> o(initial);
  o = std::move(source);
  if (o->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_assign_rvalue_engaged_ok() {
  AssignsAsCopy initial;
  AssignsAsCopy source;
  std::optional<AssignsAsCopy> o(initial);
  o = std::move(source);
  if (o->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a reference binds only an object with at most its cv-qualifiers
struct Input {};

struct RvalueQualified {
  int marker;
  RvalueQualified(const volatile Input&&) : marker(7) {}
  RvalueQualified(Input&&) : marker(1) {}
};

struct RvalueQualifiedReversed {
  int marker;
  RvalueQualifiedReversed(Input&&) : marker(1) {}
  RvalueQualifiedReversed(const volatile Input&&) : marker(7) {}
};

int optional_volatile_rvalue_bad() {
  volatile Input input;
  std::optional<RvalueQualified> p;
  p.emplace(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_volatile_rvalue_ok() {
  volatile Input input;
  std::optional<RvalueQualified> p;
  p.emplace(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_volatile_rvalue_reversed_bad() {
  volatile Input input;
  std::optional<RvalueQualifiedReversed> p;
  p.emplace(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int optional_volatile_rvalue_reversed_ok() {
  volatile Input input;
  std::optional<RvalueQualifiedReversed> p;
  p.emplace(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct VectorQualified {
  int marker;
  int* ptr = nullptr;
  VectorQualified(const volatile Input&&) : marker(7) {}
  VectorQualified(Input&&) : marker(1) {}
  ~VectorQualified() { delete ptr; }
};

struct VectorQualifiedReversed {
  int marker;
  int* ptr = nullptr;
  VectorQualifiedReversed(Input&&) : marker(1) {}
  VectorQualifiedReversed(const volatile Input&&) : marker(7) {}
  ~VectorQualifiedReversed() { delete ptr; }
};

int vector_volatile_rvalue_bad() {
  volatile Input input;
  std::vector<VectorQualified> v;
  auto& item = v.emplace_back(std::move(input));
  if (item.marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int vector_volatile_rvalue_ok() {
  volatile Input input;
  std::vector<VectorQualified> v;
  auto& item = v.emplace_back(std::move(input));
  if (item.marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int vector_volatile_rvalue_reversed_bad() {
  volatile Input input;
  std::vector<VectorQualifiedReversed> v;
  auto& item = v.emplace_back(std::move(input));
  if (item.marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int vector_volatile_rvalue_reversed_ok() {
  volatile Input input;
  std::vector<VectorQualifiedReversed> v;
  auto& item = v.emplace_back(std::move(input));
  if (item.marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// another allocator constructs the element with its own construct, here
// copying from an rvalue: the model keeps the first matching constructor
struct Element {
  int marker;
  int* owned = nullptr;
  Element() : marker(0) {}
  Element(const Element&) : marker(7) {}
  Element(Element&&) : marker(1) {}
  ~Element() { delete owned; }
};

template <class T>
struct CopyAllocator {
  using value_type = T;
  CopyAllocator() = default;
  template <class U>
  CopyAllocator(const CopyAllocator<U>&) {}
  T* allocate(std::size_t n) { return std::allocator<T>{}.allocate(n); }
  void deallocate(T* p, std::size_t n) {
    std::allocator<T>{}.deallocate(p, n);
  }
  void construct(T* p, T&& source) {
    ::new (p) T(static_cast<const T&>(source));
  }
  void construct(T* p, const T& source) { ::new (p) T(source); }
};

int custom_allocator_emplace_back_bad() {
  Element source;
  std::vector<Element, CopyAllocator<Element>> v;
  auto& item = v.emplace_back(std::move(source));
  if (item.marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int custom_allocator_emplace_back_ok() {
  Element source;
  std::vector<Element, CopyAllocator<Element>> v;
  auto& item = v.emplace_back(std::move(source));
  if (item.marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int custom_allocator_push_back_bad() {
  Element source;
  std::vector<Element, CopyAllocator<Element>> v;
  v.push_back(std::move(source));
  if (v.back().marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int custom_allocator_push_back_ok() {
  Element source;
  std::vector<Element, CopyAllocator<Element>> v;
  v.push_back(std::move(source));
  if (v.back().marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// the IR keeps the type arguments of a class template...
template <class T>
struct Box {};

struct TypeArgument {
  int marker;
  TypeArgument(const Box<long>&) : marker(1) {}
  TypeArgument(Box<long>&&) : marker(7) {}
};

int type_template_argument_bad() {
  auto p = std::make_shared<TypeArgument>(Box<long>{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int type_template_argument_ok() {
  auto p = std::make_shared<TypeArgument>(Box<long>{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// ... but drops the type of an integral template argument, so Tag<1> and
// Tag<1L> look the same and the previous selection is kept
template <auto N>
struct Tag {};

struct IntegralArgument {
  int marker;
  IntegralArgument(const Tag<1>&) : marker(7) {}
  IntegralArgument(Tag<1L>&&) : marker(1) {}
};

int integral_template_argument_bad() {
  auto p = std::make_shared<IntegralArgument>(Tag<1>{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int integral_template_argument_ok() {
  auto p = std::make_shared<IntegralArgument>(Tag<1>{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// ... nor does it keep the exception specification or the ellipsis of a
// function type
template <class Signature>
struct FunctionTag {};

struct ExceptionSpecification {
  int marker;
  ExceptionSpecification(const FunctionTag<long(long)>&) : marker(7) {}
  ExceptionSpecification(FunctionTag<long(long) noexcept>&&) : marker(1) {}
};

int exception_specification_bad() {
  auto p =
      std::make_shared<ExceptionSpecification>(FunctionTag<long(long)>{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int exception_specification_ok() {
  auto p =
      std::make_shared<ExceptionSpecification>(FunctionTag<long(long)>{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct VariadicSignature {
  int marker;
  VariadicSignature(const FunctionTag<long(long)>&) : marker(7) {}
  VariadicSignature(FunctionTag<long(long, ...)>&&) : marker(1) {}
};

int variadic_signature_bad() {
  auto p = std::make_shared<VariadicSignature>(FunctionTag<long(long)>{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int variadic_signature_ok() {
  auto p = std::make_shared<VariadicSignature>(FunctionTag<long(long)>{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a class parameter taken by value is initialized by value
struct VolatileCopyable {
  VolatileCopyable() {}
  VolatileCopyable(volatile VolatileCopyable&) {}
};

struct TakesByValue {
  int* ptr;
  explicit TakesByValue(VolatileCopyable) : ptr(nullptr) {}
};

int optional_volatile_by_value_bad() {
  volatile VolatileCopyable arg;
  std::optional<TakesByValue> result;
  result.emplace(arg);
  return *result->ptr;
}

} // namespace constructor_overload_viability
