/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positives and false negatives, as in variant_model.cpp, with libc++'s std::variant:
// its bodies are not translated, so the same unknown results follow. The last four functions are
// true positives that a variant model must keep: a nullptr or a promoted scalar selects the
// pointer, unsigned long or int alternative, and the null dereference on that branch is reported.
#include <variant>

// libc++'s variant, whose headers are outside the project: the library
// functions get no body here either, so a variant model would apply here too,
// through libc++'s own helpers.
#if __cplusplus >= 201703L
#include <utility>

namespace variant_libcxx {

using V = std::variant<int*, long>;

int* pointer_or_null(const V& v) {
  if (std::holds_alternative<int*>(v)) {
    return std::get<int*>(v);
  }
  if (std::holds_alternative<long>(v)) {
    static int k;
    return &k;
  }
  return nullptr;
}

int FP_known_alternative_through_callee_ok() {
  int x = 1;
  V v = &x;
  return *pointer_or_null(v);
}

int FP_index_matches_construction_ok() {
  V v = 3L;
  if (v.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int FN_stored_null_payload_bad() {
  V v = static_cast<int*>(nullptr);
  return *std::get<int*>(v);
}

int FP_assignment_changes_alternative_ok() {
  V v = static_cast<int*>(nullptr);
  v = 2L;
  if (std::holds_alternative<int*>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int FN_same_alternative_assignment_through_reference_bad() {
  int x = 1;
  V v = &x;
  int*& r = std::get<int*>(v);
  v = static_cast<int*>(nullptr);
  return *r;
}

int FN_default_construction_null_pointer_bad() {
  V v;
  return *std::get<0>(v);
}

int pointer_to_const_is_not_an_exact_alternative_bad() {
  const int k = 7;
  const int* p = &k;
  std::variant<int*, const void*> v(p);
  if (v.index() == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int get_if_accepts_null(V* v) { return std::get_if<long>(v) == nullptr; }

int get_if_given_null_ok() { return get_if_accepts_null(nullptr); }

// a trivially copyable class alternative can still be built or assigned by a
// constructor or an assignment template of its own: not modelled
struct Picky {
  int* p;
  explicit Picky(int* q) : p(q) {}
  Picky(const Picky&) = default;
  template <class U>
  Picky(U&&) : p(nullptr) {}
};

int class_alternative_rvalue_construction_bad() {
  int x = 7;
  Picky a(&x);
  std::variant<Picky, int> v(std::move(a));
  if (std::get<Picky>(v).p == nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int class_alternative_variant_move_bad() {
  int x = 7;
  const Picky a(&x);
  std::variant<Picky, int> source(a);
  std::variant<Picky, int> dest(std::move(source));
  if (std::get<Picky>(dest).p == nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Repairs {
  int* p;
  explicit Repairs(int* q) : p(q) {}
  Repairs(const Repairs&) = default;
  template <class U>
  Repairs(U&&) : p(&replacement) {}
  static int replacement;
};
int Repairs::replacement = 1;

int class_alternative_constructor_template_ok() {
  Repairs input(static_cast<int*>(nullptr));
  std::variant<Repairs, int> v(std::move(input));
  return *std::get<Repairs>(v).p;
}

using NullOrInt = std::variant<int, int*>;

int nullptr_construction_selects_pointer_bad() {
  NullOrInt v = nullptr;
  if (v.index() == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int nullptr_assignment_selects_pointer_bad() {
  NullOrInt v = 5;
  v = nullptr;
  if (std::holds_alternative<int*>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

enum Wide : unsigned long { WideZero };
using WideEnumVariant = std::variant<int, unsigned long>;

int fixed_enum_promotion_selects_ulong_bad(Wide n) {
  WideEnumVariant v(n);
  if (v.index() == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

using ShortOrInt = std::variant<unsigned short, int>;

int char16_promotion_selects_int_bad(char16_t ch) {
  ShortOrInt v(ch);
  if (v.index() == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

} // namespace variant_libcxx
#endif
