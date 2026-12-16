/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <utility>

// A reference to an object of one of several types. data<T>() returns the object when it has
// type T and null otherwise, and isType<T>() tells which. Both ask a registry whose answers the
// analysis cannot see, so today each call is independent of the others: a guarded data<T>()
// is reported as if the guard had not been made (the FP_ cases).
//
// The registry's mapping is stable: the same index and name always get the same answer. A type
// is recorded only together with a non-null object (set() refuses null, and so does
// pointAtInt()), and the registry has no type at index -1, so isType<T>() implies that data<T>()
// is not null.
//
// PulseModelsCpp.TypeTaggedRef models such a class, but it is bound to no class: these
// expectations are those of the analysis without the model.

namespace type_tagged_ref {

struct TypeRegistry;
TypeRegistry* typeRegistry();
// whether the type at [index] is [type_name]; never true for index -1
bool registryHasType(TypeRegistry* registry, int index, const char* type_name);
// the index of [type_name], never -1
int registryIndexOf(TypeRegistry* registry, const char* type_name);

template <typename T>
struct TypeName {
  static const char* get();
};

enum class Kind : int { first, second };

namespace hidden {
namespace {
enum class Kind : int { first, second };
} // namespace
using LocalKind = Kind;
// spelt hidden::Kind too
enum class Kind : int { first, second };
} // namespace hidden

class TaggedRef {
 public:
  TaggedRef() : index_(-1), ptr_(nullptr) {}
  TaggedRef(const TaggedRef& other) = default;

  TaggedRef& operator=(const TaggedRef& other) {
    index_ = other.index_;
    ptr_ = other.ptr_;
    return *this;
  }

  TaggedRef& operator=(TaggedRef&& other) {
    index_ = other.index_;
    ptr_ = other.ptr_;
    other.reset();
    return *this;
  }

  template <typename T>
  bool isType() const {
    return registryHasType(typeRegistry(), index_, TypeName<T>::get());
  }

  template <typename T>
  T* data() const {
    return isType<T>() ? static_cast<T*>(ptr_) : nullptr;
  }

  // a const accessor too, but it takes the object: the reference is cleared
  template <typename T>
  T* data() const volatile {
    T* object = const_cast<const TaggedRef*>(this)->data<T>();
    index_ = -1;
    return object;
  }

  template <typename T>
  void set(T* object) {
    if (object == nullptr) {
      reset();
      return;
    }
    index_ = registryIndexOf(typeRegistry(), TypeName<T>::get());
    ptr_ = object;
  }

  // same name as the accessor, but sets the reference
  template <typename T>
  void data(T* object) {
    set(object);
  }

  void reset() {
    index_ = -1;
    ptr_ = nullptr;
  }

  // [fallback] if the object does not have type T; otherwise clears the reference before
  // returning data<T>(), which is then null
  template <typename T>
  T* clearThenData(T* fallback) {
    if (!isType<T>()) {
      return fallback;
    }
    index_ = -1;
    return data<T>();
  }

  void swap(TaggedRef& other) {
    std::swap(index_, other.index_);
    std::swap(ptr_, other.ptr_);
  }

 private:
  mutable int index_; // cleared by data<T>() const volatile
  void* ptr_;
};

// reads the reference only
void inspect(const TaggedRef& ref);

// makes [ref] refer to [*object]; [object] must not be null
void pointAtInt(TaggedRef& ref, int* object);

// clears [ref]
void clearRef(TaggedRef& ref);

struct Holder {
  TaggedRef ref;
};

// outlives every reference to it
int an_int = 42;

int FP_guarded_data_ok(const TaggedRef& ref) {
  if (ref.isType<int>()) {
    return *ref.data<int>();
  }
  return 0;
}

int FP_early_return_guard_ok(const TaggedRef& ref) {
  if (!ref.isType<int>()) {
    return 0;
  }
  return *ref.data<int>();
}

int FP_guarded_member_ok(const Holder& holder) {
  if (holder.ref.isType<int>()) {
    return *holder.ref.data<int>();
  }
  return 0;
}

int FP_guard_kept_across_const_call_ok(const TaggedRef& ref) {
  if (ref.isType<int>()) {
    inspect(ref);
    return *ref.data<int>();
  }
  return 0;
}

int negated_guard_bad(const TaggedRef& ref) {
  if (!ref.isType<int>()) {
    return *ref.data<int>();
  }
  return 0;
}

int negated_guard_kept_across_const_call_bad(const TaggedRef& ref) {
  if (!ref.isType<int>()) {
    inspect(ref);
    return *ref.data<int>();
  }
  return 0;
}

// a non-const method clears the reference
int reset_after_guard_bad(TaggedRef& ref) {
  if (ref.isType<int>()) {
    ref.reset();
    return *ref.data<int>();
  }
  return 0;
}

// so does a method of another holder that is passed the reference
int swap_with_empty_after_guard_bad(TaggedRef& ref) {
  if (ref.isType<int>()) {
    TaggedRef empty;
    empty.swap(ref);
    return *ref.data<int>();
  }
  return 0;
}

// so does a const volatile accessor, which writes mutable state, next to the const one
int volatile_data_after_guard_bad(const TaggedRef& ref) {
  if (ref.isType<int>()) {
    static_cast<const volatile TaggedRef&>(ref).data<int>();
    return *ref.data<int>();
  }
  return 0;
}

// and so does an unknown function
int clear_ref_after_guard_bad(TaggedRef& ref) {
  if (ref.isType<int>()) {
    clearRef(ref);
    return *ref.data<int>();
  }
  return 0;
}

// a method tests, clears and reads the reference
int cleared_inside_method_bad(TaggedRef& ref) {
  return *ref.clearThenData(&an_int);
}

int FP_set_after_negated_guard_ok(TaggedRef& ref) {
  if (!ref.isType<int>()) {
    ref.set(&an_int);
    return *ref.data<int>();
  }
  return 0;
}

int FP_same_name_setter_after_negated_guard_ok(TaggedRef& ref) {
  if (!ref.isType<int>()) {
    ref.data(&an_int);
    return *ref.data<int>();
  }
  return 0;
}

int FP_assign_after_negated_guard_ok(TaggedRef& ref) {
  TaggedRef other;
  other.set(&an_int);
  if (!ref.isType<int>()) {
    ref = other;
    return *ref.data<int>();
  }
  return 0;
}

int FP_move_assign_after_negated_guard_ok(TaggedRef& ref) {
  if (!ref.isType<int>()) {
    TaggedRef other;
    other.set(&an_int);
    ref = std::move(other);
    return *ref.data<int>();
  }
  return 0;
}

int FP_swap_argument_after_negated_guard_ok(TaggedRef& ref) {
  if (!ref.isType<int>()) {
    TaggedRef other;
    other.set(&an_int);
    other.swap(ref);
    return *ref.data<int>();
  }
  return 0;
}

int FP_unknown_call_after_negated_guard_ok(TaggedRef& ref) {
  if (!ref.isType<int>()) {
    pointAtInt(ref, &an_int);
    return *ref.data<int>();
  }
  return 0;
}

// an enum is translated to its integer type, and the spelling of its name omits anonymous
// namespaces: it has no identity that the model can trust
int FP_guarded_enum_data_ok(const TaggedRef& ref) {
  if (ref.isType<Kind>()) {
    return (int)*ref.data<Kind>();
  }
  return 0;
}

// an enum and its underlying type are two types
int enum_and_underlying_type_differ_bad(const TaggedRef& ref) {
  if (ref.isType<int>() && !ref.isType<Kind>()) {
    int* null = nullptr;
    return *null;
  }
  return 0;
}

// so are two enums spelt the same way, one in an anonymous namespace
int same_spelling_enums_differ_bad(const TaggedRef& ref) {
  if (ref.isType<hidden::LocalKind>() && !ref.isType<hidden::Kind>()) {
    int* null = nullptr;
    return *null;
  }
  return 0;
}

int guarded_other_type_bad(const TaggedRef& ref) {
  if (ref.isType<int>()) {
    return (int)*ref.data<float>();
  }
  return 0;
}

int unguarded_data_bad(const TaggedRef& ref) { return *ref.data<int>(); }

} // namespace type_tagged_ref
