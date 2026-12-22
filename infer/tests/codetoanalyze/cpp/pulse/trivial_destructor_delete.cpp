/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <memory>
#include <optional>

namespace trivial_destructor_delete {

struct Pod {
  int* p;
};

// a trivially destructible struct: deleting it does not free what it points to
void delete_pod_leaks_member_bad() {
  Pod* s = new Pod{new int(1)};
  delete s;
}

void delete_pod_after_member_ok() {
  Pod* s = new Pod{new int(1)};
  delete s->p;
  delete s;
}

void unique_ptr_pod_leaks_member_bad() { std::unique_ptr<Pod> s(new Pod{new int(1)}); }

void shared_ptr_pod_leaks_member_bad() { std::shared_ptr<Pod> s(new Pod{new int(1)}); }

int use_after_delete_pod_bad() {
  Pod* s = new Pod{nullptr};
  delete s;
  return s->p == nullptr;
}

struct Owner {
  explicit Owner(int* q) : p(q) {}
  ~Owner() { delete p; }
  int* p;
};

// the destructor frees the member
void delete_owner_ok() {
  Owner* s = new Owner(new int(1));
  delete s;
}

// the default deleter deletes the FILE, so it is never closed
void unique_ptr_file_default_deleter_bad(const char* path) {
  std::unique_ptr<FILE> f(fopen(path, "r"));
}

void unique_ptr_file_fclose_deleter_ok(const char* path) {
  std::unique_ptr<FILE, int (*)(FILE*)> f(fopen(path, "r"), fclose);
}

struct CopyCounted {
  explicit CopyCounted(int* q) : p(q) {}
  CopyCounted(const CopyCounted& other) : p(other.p) {}
  int* p;
};

// FALSE NEGATIVE: the destructor is trivial, but the user copy constructor makes the class not
// trivially copyable, which is the only test available, so the destructor is still called as an
// unknown function and the member is not reported
void FN_delete_copy_counted_leaks_member_bad() {
  CopyCounted* s = new CopyCounted(new int(1));
  delete s;
}

#if __cplusplus >= 201703L
// std::optional<int> is trivially copyable, so its destructor is trivial, but it is modelled: the
// contained value lives in the storage of the optional, which a pointer into it can no longer read
int delete_optional_then_use_contained_bad() {
  auto* o = new std::optional<int>(7);
  int* p = &**o;
  delete o;
  return *p;
}

int unique_ptr_optional_then_use_contained_bad() {
  int* p;
  {
    std::unique_ptr<std::optional<int>> o(new std::optional<int>(7));
    p = &**o;
  }
  return *p;
}

int shared_ptr_optional_then_use_contained_bad() {
  int* p;
  {
    std::shared_ptr<std::optional<int>> o(new std::optional<int>(7));
    p = &**o;
  }
  return *p;
}

int delete_optional_after_use_contained_ok() {
  auto* o = new std::optional<int>(7);
  int* p = &**o;
  int x = *p;
  delete o;
  return x;
}

// the inner optional lives in the storage of the outer one, and so does its own contained value
int delete_nested_optional_then_use_inner_bad() {
  auto* o = new std::optional<std::optional<int>>(std::in_place, std::in_place, 42);
  int& ref = ***o;
  delete o;
  return ref;
}

using InnerOptional = std::optional<int>;
using NestedOptional = std::optional<InnerOptional>;

// the inner optional is trivially destructible too, so it may be destroyed before the outer one
void end_inner_optional_then_delete_outer_ok() {
  auto* o = new NestedOptional(std::in_place, std::in_place, 7);
  (**o).~InnerOptional();
  delete o;
}

// the analysis goes on after the delete
void leak_after_end_inner_optional_then_delete_outer_bad() {
  auto* o = new NestedOptional(std::in_place, std::in_place, 7);
  (**o).~InnerOptional();
  delete o;
  int* q = new int(1);
  *q = 2;
}

void end_innermost_optional_then_delete_outer_ok() {
  auto* o = new std::optional<NestedOptional>(std::in_place, std::in_place, std::in_place, 7);
  (***o).~InnerOptional();
  delete o;
}

void delete_nested_optional(NestedOptional* o) { delete o; }

// the summary of the deleting function does not require the inner optional to be alive
void end_inner_optional_then_delete_through_callee_ok() {
  auto* o = new NestedOptional(std::in_place, std::in_place, 7);
  (**o).~InnerOptional();
  delete_nested_optional(o);
}

void leak_after_end_inner_optional_then_delete_through_callee_bad() {
  auto* o = new NestedOptional(std::in_place, std::in_place, 7);
  (**o).~InnerOptional();
  delete_nested_optional(o);
  int* q = new int(1);
  *q = 2;
}

// FALSE NEGATIVE: the summary of the deleting function ends the lifetime of the inner optional's
// contained value only if that function accessed it, as it must not require the inner optional to
// be alive (see end_inner_optional_then_delete_through_callee_ok)
int FN_delete_nested_optional_through_callee_then_use_inner_bad() {
  auto* o = new NestedOptional(std::in_place, std::in_place, 7);
  int* p = &***o;
  delete_nested_optional(o);
  return *p;
}

struct TrivialPayload {
  int value;
  ~TrivialPayload() = default;
};

// a trivially destructible object may be destroyed before its storage is released: the trivial
// destructor of the optional does not destroy it a second time
void end_contained_lifetime_then_delete_optional_ok() {
  auto* o = new std::optional<TrivialPayload>(std::in_place);
  (**o).~TrivialPayload();
  delete o;
}

// the analysis goes on after the delete
void leak_after_end_contained_lifetime_then_delete_optional_bad() {
  auto* o = new std::optional<TrivialPayload>(std::in_place);
  (**o).~TrivialPayload();
  delete o;
  int* q = new int(1);
  *q = 2;
}

struct ReferenceHolder {
  int& external;
};

// the storage of the optional holds the reference, not the object it refers to
int delete_optional_of_reference_holder_then_use_referent_ok() {
  int* p = new int(42);
  auto* o = new std::optional<ReferenceHolder>(ReferenceHolder{*p});
  int& ref = (**o).external;
  delete o;
  int result = ref;
  delete p;
  return result;
}

// this suite's .inferconfig has a free pattern that matches the destructor of
// std::optional<TrivialFreeTag> alone: deleting the optional runs the model, not the free
struct TrivialFreeTag {
  int v;
};

void delete_optional_named_like_free_pattern_ok() {
  auto* o = new std::optional<TrivialFreeTag>(TrivialFreeTag{1});
  delete o;
}

int delete_optional_named_like_free_pattern_then_use_bad() {
  auto* o = new std::optional<TrivialFreeTag>(TrivialFreeTag{1});
  int* p = &(**o).v;
  delete o;
  return *p;
}

// the analysis goes on after the delete
void leak_after_delete_optional_named_like_free_pattern_bad() {
  auto* o = new std::optional<TrivialFreeTag>(TrivialFreeTag{1});
  delete o;
  int* q = new int(1);
  *q = 2;
}
#endif

namespace unmodelled {
template <typename T>
struct optional {
  T* p;
};
} // namespace unmodelled

// trivially copyable and not modelled, although named like the standard class: its destructor is
// still not called, so the member's leak is reported
void delete_unmodelled_optional_leaks_member_bad() {
  auto* o = new unmodelled::optional<int>{new int(1)};
  delete o;
}

} // namespace trivial_destructor_delete

// stand-in for the reference specialization of boost::optional, which binds an object it does not
// own
namespace boost {
template <typename T>
struct optional;
template <typename T>
struct optional<T&> {
  T* p;
  explicit optional(T& value) : p(&value) {}
  T& get() const { return *p; }
};
} // namespace boost

namespace trivial_destructor_delete {

// deleting the optional leaves the object it refers to alive
int delete_reference_optional_then_use_referent_ok() {
  int value = 42;
  auto* o = new boost::optional<int&>(value);
  int& ref = o->get();
  delete o;
  return ref;
}

// the analysis goes on after the delete
void leak_after_delete_reference_optional_bad() {
  int value = 42;
  auto* o = new boost::optional<int&>(value);
  int& ref = o->get();
  delete o;
  int* q = new int(ref);
  *q = 9;
}

} // namespace trivial_destructor_delete

// this suite's --pulse-model-return-nullable pattern matches the name of this struct's destructor
struct dangerous_trivial_pod {
  int* p;
};

namespace trivial_destructor_delete {

// the pattern is for functions of the program: the trivial destructor is still not called, so
// the member's leak is reported
void delete_pod_named_like_pattern_leaks_member_bad() {
  auto* s = new dangerous_trivial_pod{new int(1)};
  delete s;
}

} // namespace trivial_destructor_delete

#if __cplusplus >= 201703L
#include <type_traits>
#include <vector>

namespace trivial_destructor_delete {

using VectorIterator = std::vector<int>::iterator;
static_assert(std::is_trivially_copyable<std::optional<VectorIterator>>::value,
              "the destructor of the optional is trivial");

// a copy of an iterator is an object of its own: the end of the contained copy leaves the
// original and the other copies valid
int use_iterator_after_delete_optional_of_its_copy_ok() {
  std::vector<int> v(1, 7);
  VectorIterator it = v.begin();
  auto* o = new std::optional<VectorIterator>(it);
  delete o;
  return *it;
}

int use_copy_of_contained_iterator_after_delete_ok() {
  std::vector<int> v(1, 7);
  auto* o = new std::optional<VectorIterator>(v.begin());
  VectorIterator copy = **o;
  delete o;
  return *copy;
}

int use_iterator_after_delete_optional_of_another_copy_ok() {
  std::vector<int> v(1, 7);
  VectorIterator it = v.begin();
  auto* deleted = new std::optional<VectorIterator>(it);
  auto* kept = new std::optional<VectorIterator>(it);
  delete deleted;
  int x = ***kept;
  delete kept;
  return x;
}

void leak_after_use_iterator_after_delete_optional_of_its_copy_bad() {
  std::vector<int> v(1, 7);
  VectorIterator it = v.begin();
  auto* o = new std::optional<VectorIterator>(it);
  delete o;
  int* q = new int(*it);
  *q = 2;
}

int use_contained_iterator_after_delete_bad() {
  std::vector<int> v(1, 7);
  auto* o = new std::optional<VectorIterator>(v.begin());
  VectorIterator* p = &**o;
  delete o;
  return **p;
}

// the element belongs to the vector
int use_element_after_delete_optional_of_iterator_ok() {
  std::vector<int> v(1, 7);
  auto* o = new std::optional<VectorIterator>(v.begin());
  int& element = ***o;
  delete o;
  return element;
}

// an empty copy of an optional holds no value to end: the access to its empty source is still
// reported as the access to an empty optional, in the caller where the source is empty
int access_empty_source_after_delete_empty_copy_bad(std::optional<int>& src) {
  if (src.has_value()) {
    return 0;
  }
  auto* copy = new std::optional<int>(src);
  delete copy;
  return *src;
}

int access_known_empty_source_after_delete_empty_copy_bad() {
  std::optional<int> src;
  return access_empty_source_after_delete_empty_copy_bad(src);
}

void delete_int_optional(std::optional<int>* o) { delete o; }

int access_empty_source_after_callee_deletes_empty_copy_bad(std::optional<int>& src) {
  if (src.has_value()) {
    return 0;
  }
  auto* copy = new std::optional<int>(src);
  delete_int_optional(copy);
  return *src;
}

int access_known_empty_source_after_callee_deletes_empty_copy_bad() {
  std::optional<int> src;
  return access_empty_source_after_callee_deletes_empty_copy_bad(src);
}

int value_of_empty_source_after_delete_empty_copy_bad(std::optional<int>& src) {
  if (src.has_value()) {
    return 0;
  }
  auto* copy = new std::optional<int>(src);
  delete copy;
  return src.value();
}

void leak_after_catch_empty_source_after_delete_empty_copy_bad(std::optional<int>& src) {
  if (src.has_value()) {
    return;
  }
  auto* copy = new std::optional<int>(src);
  delete copy;
  try {
    (void)src.value();
  } catch (const std::bad_optional_access&) {
    int* q = new int(1);
    *q = 2;
  }
}

// FALSE NEGATIVE: the contained value is ended only where the optional is known to be engaged, so
// that the value an empty copy shares with its source is never ended; the deleting function does
// not know it, and its summary ends nothing in the caller
int FN_delete_engaged_optional_through_callee_then_use_bad() {
  auto* o = new std::optional<int>(7);
  int* p = &**o;
  delete_int_optional(o);
  return *p;
}

struct DeleteIntOptional {
  void operator()(std::optional<int>* o) const { delete o; }
};

// FALSE NEGATIVE: as above, the deleter does not know that the optional is engaged
int FN_unique_ptr_optional_custom_deleter_then_use_bad() {
  int* p;
  {
    std::unique_ptr<std::optional<int>, DeleteIntOptional> u(new std::optional<int>(7));
    p = &**u;
  }
  return *p;
}

struct WithOptionalMember {
  std::optional<int> member;
};
static_assert(std::is_trivially_copyable<std::optional<WithOptionalMember>>::value,
              "the destructor of the optional is trivial");

// FALSE NEGATIVE: only optionals that are the contained value of an optional are ended with it,
// not those that are members of the contained value
int FN_delete_optional_then_use_value_of_optional_member_bad() {
  auto* o = new std::optional<WithOptionalMember>(WithOptionalMember{7});
  int* p = &*(**o).member;
  delete o;
  return *p;
}

} // namespace trivial_destructor_delete
#endif
