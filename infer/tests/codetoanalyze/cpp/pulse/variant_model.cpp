/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positives and false negatives. Beyond the alternative a construction from one
// alternative, a copy, a check or a std::visit records (visit_alternatives.cpp), std::variant has
// no model, so when its bodies are not available a variant's active alternative and payload are
// unknown after every operation: a check that the analysis cannot decide leaves the
// wrong-alternative branch open (the FP_ rows), and the payload stored, copied, moved or assigned
// is lost before it is dereferenced (the FN_ rows). The rows flip when the variant is modelled
// for scalar alternatives; the other _bad rows are reported today and must stay so.

// std::variant as Infer sees it when the standard library headers are not
// translated: the class and the helpers are declared but have no body. std::get
// is defined, in the shape libstdc++ gives it, in terms of the helpers. No
// standard header is included, so nothing else can supply them.
namespace std {
typedef __SIZE_TYPE__ size_t;

template <size_t N, class T, class... Ts>
struct __variant_nth {
  typedef typename __variant_nth<N - 1, Ts...>::type type;
};
template <class T, class... Ts>
struct __variant_nth<0, T, Ts...> {
  typedef T type;
};

template <class T, class... Ts>
struct __variant_index_of;
template <class T, class... Ts>
struct __variant_index_of<T, T, Ts...> {
  static constexpr size_t value = 0;
};
template <class T, class U, class... Ts>
struct __variant_index_of<T, U, Ts...> {
  static constexpr size_t value = 1 + __variant_index_of<T, Ts...>::value;
};

void __throw_bad_variant_access(bool valueless);

template <class... Ts>
class variant {
 public:
  variant() noexcept;
  variant(const variant& other);
  variant(variant&& other) noexcept;
  template <class T>
  variant(T&& t);
  ~variant();
  variant& operator=(const variant& other);
  template <class T>
  variant& operator=(T&& t);
  size_t index() const noexcept;
  bool valueless_by_exception() const noexcept;

 private:
  unsigned char storage_[16];
  unsigned char index_;
};

template <class T, class... Ts>
bool holds_alternative(const variant<Ts...>& v) noexcept;

template <class T, class... Ts>
T* get_if(variant<Ts...>* v) noexcept;

namespace __detail {
namespace __variant {
template <size_t N, class... Ts>
typename __variant_nth<N, Ts...>::type& __get(variant<Ts...>& v) noexcept;
template <size_t N, class... Ts>
const typename __variant_nth<N, Ts...>::type& __get(
    const variant<Ts...>& v) noexcept;
} // namespace __variant
} // namespace __detail

template <size_t N, class... Ts>
typename __variant_nth<N, Ts...>::type& get(variant<Ts...>& v) {
  if (v.index() != N) {
    __throw_bad_variant_access(v.valueless_by_exception());
  }
  return __detail::__variant::__get<N>(v);
}

template <size_t N, class... Ts>
const typename __variant_nth<N, Ts...>::type& get(const variant<Ts...>& v) {
  if (v.index() != N) {
    __throw_bad_variant_access(v.valueless_by_exception());
  }
  return __detail::__variant::__get<N>(v);
}

template <class T, class... Ts>
T& get(variant<Ts...>& v) {
  return get<__variant_index_of<T, Ts...>::value>(v);
}

template <class T, class... Ts>
const T& get(const variant<Ts...>& v) {
  return get<__variant_index_of<T, Ts...>::value>(v);
}
} // namespace std

namespace variant_model {

typedef std::variant<int*, long> V;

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

// the alternative a variant was constructed with decides what the observers see
int known_alternative_through_callee_ok() {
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

int FP_constructed_variant_not_valueless_ok() {
  V v = 3L;
  if (v.valueless_by_exception()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

typedef std::variant<long, char, int*> W;

int* last_or_null(const W& w) {
  if (std::holds_alternative<int*>(w)) {
    return std::get<2>(w);
  }
  return nullptr;
}

int alternative_in_last_position_ok() {
  int x = 1;
  W w = &x;
  return *last_or_null(w);
}

// the contained value is the one the variant was constructed from
int FN_stored_null_payload_bad() {
  V v = static_cast<int*>(nullptr);
  return *std::get<int*>(v);
}

int stored_payload_ok() {
  int x = 1;
  V v = &x;
  return *std::get<int*>(v);
}

// a variant from the caller can hold any alternative, or be valueless: the null
// return of [pointer_or_null] stays possible (latent, as it depends on the
// caller)
int deref_unknown_variant_bad(const V& v) { return *pointer_or_null(v); }

int valueless_unknown_variant_bad(const V& v) {
  if (v.valueless_by_exception()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// an unknown call that changes a variant also changes its alternative
void unknown_change(V& v);

// a variant changed by an unknown call may be valueless
int FN_valueless_after_unknown_change_bad() {
  V v = static_cast<int*>(nullptr);
  unknown_change(v);
  return valueless_unknown_variant_bad(v);
}

int constructed_variant_reaches_no_valueless_branch_ok() {
  V v = static_cast<int*>(nullptr);
  return valueless_unknown_variant_bad(v);
}

int alternative_after_unknown_change_bad() {
  V v = static_cast<int*>(nullptr);
  unknown_change(v);
  if (std::holds_alternative<long>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int alternative_of_parameter_after_unknown_change_bad(V& v) {
  unknown_change(v);
  if (std::holds_alternative<long>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a [std::get] of another alternative throws, so nothing after it runs
int FP_wrong_alternative_throws_ok() {
  V v = 1L;
  int* q = nullptr;
  std::get<int*>(v);
  return *q;
}

// the exception is thrown, but the frontend connects a catch block only to the
// few calls it knows to throw, so the handler is not analysed
int FN_caught_wrong_alternative_bad() {
  V v = 1L;
  try {
    return *std::get<int*>(v);
  } catch (...) {
    int* q = nullptr;
    return *q;
  }
}

// get_if stays an unknown call: it may be given null, and two of them are not
// tied to each other
int get_if_accepts_null(V* v) { return std::get_if<long>(v) == nullptr; }

int get_if_given_null_ok() { return get_if_accepts_null(nullptr); }

extern void* __infer_taint_source();
extern void __infer_taint_sink(void*);

int get_if_keeps_taint_bad() {
  __infer_taint_sink(std::get_if<long>(static_cast<V*>(__infer_taint_source())));
  return 0;
}

int FN_get_keeps_taint_bad() {
  __infer_taint_sink(std::get<int*>(*static_cast<V*>(__infer_taint_source())));
  return 0;
}

int different_alternatives_after_unknown_change_bad() {
  V v = static_cast<int*>(nullptr);
  unknown_change(v);
  int** p = std::get_if<int*>(&v);
  long* l = std::get_if<long>(&v);
  if (p != nullptr && l == nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int sibling_variants_ok() {
  int x = 1;
  V a = static_cast<int*>(nullptr);
  V b = &x;
  return *std::get<int*>(b);
}

int FN_copy_carries_payload_bad() {
  V a = static_cast<int*>(nullptr);
  V b = a;
  return *std::get<int*>(b);
}

int FN_move_carries_payload_bad() {
  V a = static_cast<int*>(nullptr);
  V b = static_cast<V&&>(a);
  return *std::get<int*>(b);
}

int copy_is_independent_ok() {
  int x = 1;
  V a = &x;
  V b = a;
  std::get<int*>(b) = nullptr;
  return *std::get<int*>(a);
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

int FN_assignment_carries_payload_bad() {
  int x = 1;
  V v = &x;
  V w = static_cast<int*>(nullptr);
  v = w;
  return *std::get<int*>(v);
}

// an assignment that keeps the alternative assigns the object in place
int FN_same_alternative_assignment_through_reference_bad() {
  int x = 1;
  V v = &x;
  int*& r = std::get<int*>(v);
  v = static_cast<int*>(nullptr);
  return *r;
}

int same_alternative_assignment_through_reference_ok() {
  int x = 1;
  V v = static_cast<int*>(nullptr);
  int*& r = std::get<int*>(v);
  v = &x;
  return *r;
}

int same_alternative_copy_assignment_through_reference_ok() {
  int x = 1;
  V v = static_cast<int*>(nullptr);
  V w = &x;
  int*& r = std::get<int*>(v);
  v = w;
  return *r;
}

int FN_write_through_reference_after_same_alternative_assignment_bad() {
  int x = 1;
  V v = &x;
  int*& r = std::get<int*>(v);
  v = &x;
  r = nullptr;
  return *std::get<int*>(v);
}

// the object of an alternative that an assignment replaces is not invalidated
int FN_reference_to_replaced_alternative_bad() {
  int x = 1;
  V v = &x;
  int*& r = std::get<int*>(v);
  v = 2L;
  return *r;
}

// default construction value-initialises the first alternative
int FN_default_construction_null_pointer_bad() {
  V v;
  return *std::get<0>(v);
}

// a pointer to const is not exactly the alternative pointer to non-const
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

// the alternative that a conversion selects is decided by an overload
// resolution that is not modelled: the construction stays an unknown call
int FP_converting_construction_not_modelled_ok() {
  std::variant<long, int*> v = 3;
  if (v.index() != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a class alternative may be built or assigned by a constructor or an
// assignment of its own, picked by an overload resolution that is not
// modelled: constructions and assignments of such variants stay unknown calls
struct Ptr {
  int* p;
};
typedef std::variant<Ptr, long> C;

int* field_or_null(const C& c) {
  if (std::holds_alternative<Ptr>(c)) {
    return std::get<Ptr>(c).p;
  }
  if (std::holds_alternative<long>(c)) {
    static int k;
    return &k;
  }
  return nullptr;
}

int class_alternative_construction_ok() {
  int x = 1;
  C c = Ptr{&x};
  return *field_or_null(c);
}

// ... but the observers of such a variant still read the same index
int class_alternative_observers_agree_ok(const C& c) {
  if (std::holds_alternative<long>(c) && c.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a member with a body is analysed, not modelled
} // namespace variant_model

template <>
std::size_t std::variant<long, char>::index() const noexcept {
  return 1;
}

namespace variant_model {
int member_with_body_is_analysed_ok() {
  std::variant<long, char> v = 1L;
  if (v.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

} // namespace variant_model
