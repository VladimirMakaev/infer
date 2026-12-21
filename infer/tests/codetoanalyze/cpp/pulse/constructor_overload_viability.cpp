/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#include <utility>

// The constructor std::make_shared runs is the one C++ overload resolution
// selects among the class's constructors. Each class sets [marker] to 7 in the
// constructor C++ selects; a [_bad] test dereferences null when 7 is set, an
// [_ok] test when it is not. Each shape comes in both declaration orders.
namespace constructor_overload_viability {

// an rvalue runs the move constructor, not the copy constructor before it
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

int rvalue_runs_move_constructor_bad() {
  CopyThenMove source;
  auto p = std::make_shared<CopyThenMove>(std::move(source));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int rvalue_runs_move_constructor_ok() {
  CopyThenMove source;
  auto p = std::make_shared<CopyThenMove>(std::move(source));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int rvalue_runs_move_constructor_reversed_bad() {
  MoveThenCopy source;
  auto p = std::make_shared<MoveThenCopy>(std::move(source));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int rvalue_runs_move_constructor_reversed_ok() {
  MoveThenCopy source;
  auto p = std::make_shared<MoveThenCopy>(std::move(source));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// control: an lvalue still runs the copy constructor
int lvalue_runs_copy_constructor_bad() {
  CopyThenMove source;
  auto p = std::make_shared<CopyThenMove>(source);
  if (p->marker == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int lvalue_runs_copy_constructor_reversed_bad() {
  MoveThenCopy source;
  auto p = std::make_shared<MoveThenCopy>(source);
  if (p->marker == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// both copy constructors and no move constructor: an rvalue binds only the
// const one, a non-const lvalue prefers the non-const one
struct ConstCopyFirst {
  int marker;
  ConstCopyFirst() : marker(1) {}
  ConstCopyFirst(const ConstCopyFirst&) : marker(0) {}
  ConstCopyFirst(ConstCopyFirst&) : marker(5) {}
};

struct NonConstCopyFirst {
  int marker;
  NonConstCopyFirst() : marker(1) {}
  NonConstCopyFirst(NonConstCopyFirst&) : marker(5) {}
  NonConstCopyFirst(const NonConstCopyFirst&) : marker(0) {}
};

int const_copy_first_rvalue_ok() {
  ConstCopyFirst source;
  auto p = std::make_shared<ConstCopyFirst>(std::move(source));
  if (p->marker != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int nonconst_copy_first_rvalue_ok() {
  NonConstCopyFirst source;
  auto p = std::make_shared<NonConstCopyFirst>(std::move(source));
  if (p->marker != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int const_copy_first_lvalue_ok() {
  ConstCopyFirst source;
  auto p = std::make_shared<ConstCopyFirst>(source);
  if (p->marker != 5) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int nonconst_copy_first_lvalue_ok() {
  NonConstCopyFirst source;
  auto p = std::make_shared<NonConstCopyFirst>(source);
  if (p->marker != 5) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int const_copy_first_const_lvalue_ok() {
  const ConstCopyFirst source;
  auto p = std::make_shared<ConstCopyFirst>(source);
  if (p->marker != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a move constructor beside both copy constructors
struct AllThreeMoveLast {
  int marker;
  AllThreeMoveLast() : marker(1) {}
  AllThreeMoveLast(const AllThreeMoveLast&) : marker(0) {}
  AllThreeMoveLast(AllThreeMoveLast&) : marker(5) {}
  AllThreeMoveLast(AllThreeMoveLast&&) : marker(7) {}
};

struct AllThreeMoveFirst {
  int marker;
  AllThreeMoveFirst() : marker(1) {}
  AllThreeMoveFirst(AllThreeMoveFirst&&) : marker(7) {}
  AllThreeMoveFirst(AllThreeMoveFirst&) : marker(5) {}
  AllThreeMoveFirst(const AllThreeMoveFirst&) : marker(0) {}
};

int all_three_rvalue_ok() {
  AllThreeMoveLast source;
  auto p = std::make_shared<AllThreeMoveLast>(std::move(source));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int all_three_rvalue_reversed_ok() {
  AllThreeMoveFirst source;
  auto p = std::make_shared<AllThreeMoveFirst>(std::move(source));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a reference binds only an object with at most its cv-qualifiers, volatile
// included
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

int volatile_rvalue_bad() {
  volatile Input input;
  auto p = std::make_shared<RvalueQualified>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int volatile_rvalue_ok() {
  volatile Input input;
  auto p = std::make_shared<RvalueQualified>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int volatile_rvalue_reversed_bad() {
  volatile Input input;
  auto p = std::make_shared<RvalueQualifiedReversed>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int volatile_rvalue_reversed_ok() {
  volatile Input input;
  auto p = std::make_shared<RvalueQualifiedReversed>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// an lvalue reference to a volatile object does not bind an rvalue
struct LvalueQualified {
  int marker;
  LvalueQualified(const Input&, const long&) : marker(7) {}
  LvalueQualified(const volatile Input&, long&&) : marker(1) {}
};

struct LvalueQualifiedReversed {
  int marker;
  LvalueQualifiedReversed(const volatile Input&, long&&) : marker(1) {}
  LvalueQualifiedReversed(const Input&, const long&) : marker(7) {}
};

int const_volatile_lvalue_reference_bad() {
  Input input;
  long value = 0;
  auto p =
      std::make_shared<LvalueQualified>(std::move(input), std::move(value));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int const_volatile_lvalue_reference_ok() {
  Input input;
  long value = 0;
  auto p =
      std::make_shared<LvalueQualified>(std::move(input), std::move(value));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int const_volatile_lvalue_reference_reversed_bad() {
  Input input;
  long value = 0;
  auto p = std::make_shared<LvalueQualifiedReversed>(std::move(input),
                                                     std::move(value));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int const_volatile_lvalue_reference_reversed_ok() {
  Input input;
  long value = 0;
  auto p = std::make_shared<LvalueQualifiedReversed>(std::move(input),
                                                     std::move(value));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// binding the pointer itself beats converting it to a pointer to const
struct PointerQualified {
  int marker;
  PointerQualified(long* const&) : marker(7) {}
  PointerQualified(const long*&&) : marker(1) {}
};

struct PointerQualifiedReversed {
  int marker;
  PointerQualifiedReversed(const long*&&) : marker(1) {}
  PointerQualifiedReversed(long* const&) : marker(7) {}
};

int exact_pointer_bad() {
  long value = 0;
  long* p = &value;
  auto owner = std::make_shared<PointerQualified>(std::move(p));
  if (owner->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int exact_pointer_ok() {
  long value = 0;
  long* p = &value;
  auto owner = std::make_shared<PointerQualified>(std::move(p));
  if (owner->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int exact_pointer_reversed_bad() {
  long value = 0;
  long* p = &value;
  auto owner = std::make_shared<PointerQualifiedReversed>(std::move(p));
  if (owner->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int exact_pointer_reversed_ok() {
  long value = 0;
  long* p = &value;
  auto owner = std::make_shared<PointerQualifiedReversed>(std::move(p));
  if (owner->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a pointer to const does not convert to a pointer to non-const, so only the
// first constructor is viable, whatever the second argument prefers
struct QualDrop {
  int marker;
  QualDrop(const volatile long*, const long&) : marker(7) {}
  QualDrop(long*, long&&) : marker(9) {}
};

struct QualDropReversed {
  int marker;
  QualDropReversed(long*, long&&) : marker(9) {}
  QualDropReversed(const volatile long*, const long&) : marker(7) {}
};

int pointer_drops_pointee_const_bad() {
  const long* p = nullptr;
  auto result = std::make_shared<QualDrop>(std::move(p), 0L);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int pointer_drops_pointee_const_ok() {
  const long* p = nullptr;
  auto result = std::make_shared<QualDrop>(std::move(p), 0L);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int pointer_drops_pointee_const_reversed_bad() {
  const long* p = nullptr;
  auto result = std::make_shared<QualDropReversed>(std::move(p), 0L);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int pointer_drops_pointee_const_reversed_ok() {
  const long* p = nullptr;
  auto result = std::make_shared<QualDropReversed>(std::move(p), 0L);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// long** converts to const long* const* but not to const long**, which would
// need const on the intermediate pointer
struct NestedQualification {
  int marker;
  NestedQualification(const long* const*, const long&) : marker(7) {}
  NestedQualification(const long**, long&&) : marker(9) {}
};

struct NestedQualificationReversed {
  int marker;
  NestedQualificationReversed(const long**, long&&) : marker(9) {}
  NestedQualificationReversed(const long* const*, const long&) : marker(7) {}
};

int pointer_converts_without_intermediate_const_bad() {
  long** p = nullptr;
  auto result = std::make_shared<NestedQualification>(std::move(p), 0L);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int pointer_converts_without_intermediate_const_ok() {
  long** p = nullptr;
  auto result = std::make_shared<NestedQualification>(std::move(p), 0L);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int pointer_converts_without_intermediate_const_reversed_bad() {
  long** p = nullptr;
  auto result =
      std::make_shared<NestedQualificationReversed>(std::move(p), 0L);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int pointer_converts_without_intermediate_const_reversed_ok() {
  long** p = nullptr;
  auto result =
      std::make_shared<NestedQualificationReversed>(std::move(p), 0L);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// of two qualification conversions, the one to the less qualified pointer wins
struct QualificationRank {
  int marker;
  QualificationRank(const volatile long*) : marker(9) {}
  QualificationRank(const long*) : marker(7) {}
};

struct QualificationRankReversed {
  int marker;
  QualificationRankReversed(const long*) : marker(7) {}
  QualificationRankReversed(const volatile long*) : marker(9) {}
};

int compare_pointer_qualification_bad() {
  long* p = nullptr;
  auto result = std::make_shared<QualificationRank>(std::move(p));
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int compare_pointer_qualification_ok() {
  long* p = nullptr;
  auto result = std::make_shared<QualificationRank>(std::move(p));
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int compare_pointer_qualification_reversed_bad() {
  long* p = nullptr;
  auto result = std::make_shared<QualificationRankReversed>(std::move(p));
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int compare_pointer_qualification_reversed_ok() {
  long* p = nullptr;
  auto result = std::make_shared<QualificationRankReversed>(std::move(p));
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a closure converts only to a std::function it can be called as, but the IR
// gives the closures of every instantiation of a templated context one type, so
// the previous selection is kept: the first matching constructor
struct Callable {
  int marker;
  Callable(std::function<long()>&&, const long&) : marker(7) {}
  Callable(std::function<void(long)>&&, long&&) : marker(9) {}
};

struct CallableReversed {
  int marker;
  CallableReversed(std::function<void(long)>&&, long&&) : marker(9) {}
  CallableReversed(std::function<long()>&&, const long&) : marker(7) {}
};

int mismatched_callable_conversion_bad() {
  auto fn = [] { return 1L; };
  auto result = std::make_shared<Callable>(std::move(fn), 0L);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int mismatched_callable_conversion_ok() {
  auto fn = [] { return 1L; };
  auto result = std::make_shared<Callable>(std::move(fn), 0L);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FN: the first matching constructor is not the one C++ selects
int FN_mismatched_callable_conversion_reversed_bad() {
  auto fn = [] { return 1L; };
  auto result = std::make_shared<CallableReversed>(std::move(fn), 0L);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FP: the first matching constructor is not the one C++ selects
int FP_mismatched_callable_conversion_reversed_ok() {
  auto fn = [] { return 1L; };
  auto result = std::make_shared<CallableReversed>(std::move(fn), 0L);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a class parameter taken by value is initialized by value: a volatile source
// is fine when the class can be copied from it
struct VolatileCopyable {
  VolatileCopyable() {}
  VolatileCopyable(volatile VolatileCopyable&) {}
};

struct TakesByValue {
  int* ptr;
  explicit TakesByValue(VolatileCopyable) : ptr(nullptr) {}
};

int make_shared_volatile_by_value_bad() {
  volatile VolatileCopyable arg;
  auto result = std::make_shared<TakesByValue>(arg);
  return *result->ptr;
}

// ... and a reference that would drop volatile is not viable
struct ByValueOrReference {
  int marker;
  ByValueOrReference(const VolatileCopyable&, long*) : marker(9) {}
  ByValueOrReference(VolatileCopyable, long*) : marker(7) {}
};

struct ByValueOrReferenceReversed {
  int marker;
  ByValueOrReferenceReversed(VolatileCopyable, long*) : marker(7) {}
  ByValueOrReferenceReversed(const VolatileCopyable&, long*) : marker(9) {}
};

int volatile_by_value_over_reference_bad() {
  volatile VolatileCopyable arg;
  long* p = nullptr;
  auto result = std::make_shared<ByValueOrReference>(arg, p);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int volatile_by_value_over_reference_ok() {
  volatile VolatileCopyable arg;
  long* p = nullptr;
  auto result = std::make_shared<ByValueOrReference>(arg, p);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int volatile_by_value_over_reference_reversed_bad() {
  volatile VolatileCopyable arg;
  long* p = nullptr;
  auto result = std::make_shared<ByValueOrReferenceReversed>(arg, p);
  if (result->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int volatile_by_value_over_reference_reversed_ok() {
  volatile VolatileCopyable arg;
  long* p = nullptr;
  auto result = std::make_shared<ByValueOrReferenceReversed>(arg, p);
  if (result->marker == 9) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a constructor with more parameters than arguments is viable when default
// arguments complete them, which the IR does not record: one better for the
// arguments is still selected...
struct DefaultedRival {
  int marker;
  DefaultedRival(const Input&) : marker(1) {}
  DefaultedRival(Input&&) : marker(7) {}
  DefaultedRival(const Input&, long extra = 0) : marker(1) {}
};

struct DefaultedRivalReversed {
  int marker;
  DefaultedRivalReversed(const Input&, long extra = 0) : marker(1) {}
  DefaultedRivalReversed(Input&&) : marker(7) {}
  DefaultedRivalReversed(const Input&) : marker(1) {}
};

int default_argument_rival_bad() {
  Input input;
  auto p = std::make_shared<DefaultedRival>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int default_argument_rival_ok() {
  Input input;
  auto p = std::make_shared<DefaultedRival>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int default_argument_rival_reversed_bad() {
  Input input;
  auto p = std::make_shared<DefaultedRivalReversed>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int default_argument_rival_reversed_ok() {
  Input input;
  auto p = std::make_shared<DefaultedRivalReversed>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// ... but when it may be the best one, the previous selection is kept: the
// first matching constructor in declaration order
struct Defaulted {
  int marker;
  Defaulted(const Input&) : marker(7) {}
  Defaulted(const Input&&) : marker(1) {}
  Defaulted(Input&&, int marker = 7) : marker(marker) {}
};

struct DefaultedReversed {
  int marker;
  DefaultedReversed(Input&&, int marker = 7) : marker(marker) {}
  DefaultedReversed(const Input&&) : marker(1) {}
  DefaultedReversed(const Input&) : marker(7) {}
};

int default_argument_bad() {
  Input input;
  auto p = std::make_shared<Defaulted>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int default_argument_ok() {
  Input input;
  auto p = std::make_shared<Defaulted>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FN: the first matching constructor is not the one C++ selects
int FN_default_argument_reversed_bad() {
  Input input;
  auto p = std::make_shared<DefaultedReversed>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FP: the first matching constructor is not the one C++ selects
int FP_default_argument_reversed_ok() {
  Input input;
  auto p = std::make_shared<DefaultedReversed>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// a C variadic constructor takes the arguments beyond its parameters by a
// conversion worse than any other
struct Ellipsis {
  int marker;
  Ellipsis(...) : marker(1) {}
  Ellipsis(const Input&) : marker(1) {}
  Ellipsis(Input&&) : marker(7) {}
};

struct EllipsisReversed {
  int marker;
  EllipsisReversed(Input&&) : marker(7) {}
  EllipsisReversed(const Input&) : marker(1) {}
  EllipsisReversed(...) : marker(1) {}
};

int ellipsis_bad() {
  Input input;
  auto p = std::make_shared<Ellipsis>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int ellipsis_ok() {
  Input input;
  auto p = std::make_shared<Ellipsis>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int ellipsis_reversed_bad() {
  Input input;
  auto p = std::make_shared<EllipsisReversed>(std::move(input));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int ellipsis_reversed_ok() {
  Input input;
  auto p = std::make_shared<EllipsisReversed>(std::move(input));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// the IR gives an enumeration the type int, so a constructor taking an int may
// take an enumeration: C++ binds the reference to the enumeration rather than
// promote it to int, and the previous selection is kept
enum Tag { tag };

struct Erased {
  int marker;
  Erased(const Tag&) : marker(7) {}
  Erased(int&&) : marker(1) {}
};

struct ErasedReversed {
  int marker;
  ErasedReversed(int&&) : marker(1) {}
  ErasedReversed(const Tag&) : marker(7) {}
};

int enumeration_bad() {
  Tag value = tag;
  auto p = std::make_shared<Erased>(std::move(value));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int enumeration_ok() {
  Tag value = tag;
  auto p = std::make_shared<Erased>(std::move(value));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FN: the first matching constructor is not the one C++ selects
int FN_enumeration_reversed_bad() {
  Tag value = tag;
  auto p = std::make_shared<ErasedReversed>(std::move(value));
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FP: the first matching constructor is not the one C++ selects
int FP_enumeration_reversed_ok() {
  Tag value = tag;
  auto p = std::make_shared<ErasedReversed>(std::move(value));
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace constructor_overload_viability
