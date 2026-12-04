/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <variant>

// libc++'s variant, whose headers are outside the project: the library
// functions get no body here either, so the model applies, through libc++'s own
// helpers.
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

int known_alternative_through_callee_ok() {
  int x = 1;
  V v = &x;
  return *pointer_or_null(v);
}

int index_matches_construction_ok() {
  V v = 3L;
  if (v.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int stored_null_payload_bad() {
  V v = static_cast<int*>(nullptr);
  return *std::get<int*>(v);
}

int assignment_changes_alternative_ok() {
  V v = static_cast<int*>(nullptr);
  v = 2L;
  if (std::holds_alternative<int*>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int same_alternative_assignment_through_reference_bad() {
  int x = 1;
  V v = &x;
  int*& r = std::get<int*>(v);
  v = static_cast<int*>(nullptr);
  return *r;
}

int default_construction_null_pointer_bad() {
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

} // namespace variant_libcxx
#endif
