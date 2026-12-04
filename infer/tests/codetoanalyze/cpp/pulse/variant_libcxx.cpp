/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <variant>

// The library has bodies here, so they are analysed and no model of
// std::variant applies: these must behave the same whether or not std::variant
// is modelled.
#if __cplusplus >= 201703L
namespace variant_libcxx {

struct Ptr {
  int* p;
};
struct Val {
  int x;
};
using V = std::variant<Ptr, Val>;

int* first_or_null(const V& v) {
  if (std::holds_alternative<Ptr>(v)) {
    return std::get<Ptr>(v).p;
  }
  if (std::holds_alternative<Val>(v)) {
    static int k;
    return &k;
  }
  return nullptr;
}

int known_alternative_through_callee_ok() {
  int x = 1;
  V v = Ptr{&x};
  return *first_or_null(v);
}

int index_matches_construction_ok() {
  V v = Val{3};
  if (v.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return std::get<Val>(v).x;
}

int stored_null_payload_bad() {
  V v = Ptr{nullptr};
  return *std::get<Ptr>(v).p;
}

int get_if_wrong_alternative_bad() {
  V v = Val{1};
  Ptr* p = std::get_if<Ptr>(&v);
  return *p->p;
}

int assignment_changes_alternative_ok() {
  V v = Ptr{nullptr};
  v = Val{2};
  if (std::holds_alternative<Ptr>(v)) {
    int* q = nullptr;
    return *q;
  }
  return std::get<Val>(v).x;
}

} // namespace variant_libcxx
#endif
