/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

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

struct Ptr {
  int* p;
};
struct Val {
  int x;
};
typedef std::variant<Ptr, Val> V;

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

// the alternative a variant was constructed with decides what the observers see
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

int constructed_variant_not_valueless_ok() {
  V v = Val{3};
  if (v.valueless_by_exception()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Other {
  long n;
};
typedef std::variant<Val, Other, Ptr> W;

int* last_or_null(const W& w) {
  if (std::holds_alternative<Ptr>(w)) {
    return std::get<2>(w).p;
  }
  return nullptr;
}

int alternative_in_last_position_ok() {
  int x = 1;
  W w = Ptr{&x};
  return *last_or_null(w);
}

// the contained object is the one the variant was constructed from
int stored_null_payload_bad() {
  V v = Ptr{nullptr};
  return *std::get<Ptr>(v).p;
}

int stored_payload_ok() {
  int x = 1;
  V v = Ptr{&x};
  return *std::get<Ptr>(v).p;
}

// a variant from the caller can hold any alternative, or be valueless: the null
// return of [first_or_null] stays possible (latent, as it depends on the
// caller)
int deref_unknown_variant_bad(const V& v) { return *first_or_null(v); }

int valueless_unknown_variant_bad(const V& v) {
  if (v.valueless_by_exception()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// get_if gives null only for an alternative known to be inactive
int unchecked_get_if_unknown_variant_ok(V& v) {
  return std::get_if<Val>(&v)->x;
}

// an unknown call that changes a variant also changes its alternative
void unknown_change(V& v);

int alternative_after_unknown_change_bad() {
  V v = Ptr{nullptr};
  unknown_change(v);
  if (std::holds_alternative<Val>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int alternative_of_parameter_after_unknown_change_bad(V& v) {
  unknown_change(v);
  if (std::holds_alternative<Val>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a [std::get] of another alternative throws, so nothing after it runs
int wrong_alternative_throws_ok() {
  V v = Val{1};
  int* q = nullptr;
  std::get<Ptr>(v);
  return *q;
}

// the exception is thrown, but the frontend connects a catch block only to the
// few calls it knows to throw, so the handler is not analysed
int FN_caught_wrong_alternative_bad() {
  V v = Val{1};
  try {
    return *std::get<Ptr>(v).p;
  } catch (...) {
    int* q = nullptr;
    return *q;
  }
}

int get_if_wrong_alternative_bad() {
  V v = Val{1};
  Ptr* p = std::get_if<Ptr>(&v);
  return *p->p;
}

int get_if_null_variant_bad() {
  V* pv = nullptr;
  return std::get_if<Val>(pv)->x;
}

int get_if_right_alternative_ok() {
  V v = Val{1};
  return std::get_if<Val>(&v)->x;
}

// get_if finds the stored pointer, which can itself be null
int get_if_stored_null_pointer_bad() {
  std::variant<int*, Val> w = static_cast<int*>(nullptr);
  int** pp = std::get_if<int*>(&w);
  return **pp;
}

int sibling_variants_ok() {
  int x = 1;
  V a = Ptr{nullptr};
  V b = Ptr{&x};
  return *std::get<Ptr>(b).p;
}

int copy_carries_payload_bad() {
  V a = Ptr{nullptr};
  V b = a;
  return *std::get<Ptr>(b).p;
}

int move_carries_payload_bad() {
  V a = Ptr{nullptr};
  V b = static_cast<V&&>(a);
  return *std::get<Ptr>(b).p;
}

int copy_is_independent_ok() {
  int x = 1;
  V a = Ptr{&x};
  V b = a;
  std::get<Ptr>(b).p = nullptr;
  return *std::get<Ptr>(a).p;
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

int assignment_carries_payload_bad() {
  int x = 1;
  V v = Ptr{&x};
  V w = Ptr{nullptr};
  v = w;
  return *std::get<Ptr>(v).p;
}

// the object that an assignment replaces is not invalidated
int FN_stale_reference_after_assignment_bad() {
  int x = 1;
  V v = Ptr{&x};
  Ptr& r = std::get<Ptr>(v);
  v = Val{2};
  return *r.p;
}

// the alternative that a conversion selects is decided by an overload
// resolution that is not modelled: the construction stays an unknown call
int FP_converting_construction_not_modelled_ok() {
  std::variant<long, Val> v = 3;
  if (v.index() != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// an alternative that owns memory is not supported: its constructor stays an
// unknown call, and so does the alternative it selects
struct Owner {
  int* p;
  explicit Owner(int* q) : p(q) {}
  Owner(const Owner& o) : p(new int(*o.p)) {}
  ~Owner() { delete p; }
};
typedef std::variant<Owner, int> O;

int FP_owning_alternative_index_ok() {
  O o = 3;
  if (o.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// ... nor what get_if returns: no null comes from the forgotten alternative
int get_if_after_unknown_construction_ok() {
  O o = 3;
  return *std::get_if<int>(&o);
}

// ... but its observers still read the same index
int owning_alternative_observers_agree_ok(const O& o) {
  if (std::holds_alternative<int>(o) && o.index() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

} // namespace variant_model
