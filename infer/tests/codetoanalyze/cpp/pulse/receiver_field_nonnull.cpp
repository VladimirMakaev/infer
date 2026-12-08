/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>

// .inferconfig lists Registry::find<Core> in pulse-model-return-nonnull-list
// with the receiver fields Holder::registry, Holder::raw_registry,
// Holder::value_registry, Holder::shared_registry, Holder::split_registry,
// Holder::split_ops and Holder::shared_ref_registry: a holder's registry
// always has a Core entry, while a registry from anywhere else may lack it. It
// also lists Registry::find_or_end, Registry::find_one_path_*,
// Registry::find_retired*, Registry::find_elsewhere and Registry::find_or_stop_*
// with Holder::registry, and analyses calls to Registry::find_one_path_*
// keeping one path only.
namespace receiver_field {

struct Core {
  int value;
};

struct Optional {
  int value;
};

void* _Nullable lookup_node(unsigned long id);
bool stop_requested();

class Registry {
 public:
  // null when the entry was not registered in this registry
  template <class T>
  T* find() {
    void* node = lookup_node(sizeof(T));
    return node != nullptr ? static_cast<T*>(node) : nullptr;
  }

  template <class T>
  const T* find() const {
    return const_cast<Registry*>(this)->find<T>();
  }

  // never null: the entry, or end() when it is absent
  Core* find_or_end() const {
    void* node = lookup_node(1);
    return node != nullptr ? static_cast<Core*>(node) : end();
  }

  static Core* end() { return reinterpret_cast<Core*>(-1L); }

  Core* find_one_path_null_first() const {
    void* node = lookup_node(2);
    if (node == nullptr) {
      return nullptr;
    }
    return static_cast<Core*>(node);
  }

  // returns null whatever the registry holds
  Core* find_retired() const { return nullptr; }

  // stops, or returns null
  Core* find_retired_or_stop() const {
    if (stop_requested()) {
      std::abort();
    }
    return nullptr;
  }

  // stops, or returns what a lookup analysed on one path only returns
  Core* find_or_stop_null_first() const {
    if (stop_requested()) {
      std::abort();
    }
    return find_one_path_null_first();
  }

  Core* find_or_stop_null_last() const {
    if (stop_requested()) {
      std::abort();
    }
    return find_one_path_null_last();
  }

  // defined elsewhere: an unknown call
  Core* _Nullable find_elsewhere() const;

  Core* find_one_path_null_last() const {
    void* node = lookup_node(3);
    if (node != nullptr) {
      return static_cast<Core*>(node);
    }
    return nullptr;
  }
};

// a pointer wrapper whose accessors are analysed from their bodies
template <class T>
class Ref {
 public:
  explicit Ref(T* ptr) : ptr_(ptr) {}
  T* operator->() const { return get(); }
  T& operator*() const { return *get(); }
  T* get() const { return ptr_; }

 private:
  T* ptr_;
};

// operator-> reaches the registry, but get() returns another one
class SplitRef {
 public:
  const Registry* operator->() const { return registry_; }
  const Registry* get() const { return fallback_; }

 private:
  const Registry* registry_;
  const Registry* fallback_;
};

// a wrapper whose accessors go through a std::shared_ptr
template <class T>
class SharedRef {
 public:
  T* operator->() const { return get(); }
  T& operator*() const { return *get(); }
  T* get() const { return target_.get(); }

 private:
  std::shared_ptr<T> target_;
};

// operator-> and operator* give different registries
class SplitOps {
 public:
  const Registry* operator->() const { return registry_; }
  const Registry& operator*() const { return *fallback_; }

 private:
  const Registry* registry_;
  const Registry* fallback_;
};

struct Holder {
  Ref<const Registry> registry;
  Ref<const Registry> other_registry;
  Registry* raw_registry;
  Registry value_registry;
  std::shared_ptr<Registry> shared_registry;
  SplitRef split_registry;
  SplitOps split_ops;
  SharedRef<const Registry> shared_ref_registry;
};

struct OtherHolder {
  Ref<const Registry> registry;
};

Holder& current_holder();
const Registry* some_registry();

int holder_field_arrow_ok(Holder& h) { return h.registry->find<Core>()->value; }

int holder_field_star_ok(Holder& h) {
  return (*h.registry).find<Core>()->value;
}

int holder_pointer_field_ok(Holder* h) {
  return h->registry->find<Core>()->value;
}

int holder_from_accessor_field_ok() {
  return current_holder().registry->find<Core>()->value;
}

int holder_field_in_lambda_ok(Holder& h) {
  auto f = [&h]() { return h.registry->find<Core>()->value; };
  return f();
}

int raw_pointer_field_ok(Holder& h) {
  return h.raw_registry->find<Core>()->value;
}

int value_field_ok(Holder& h) { return h.value_registry.find<Core>()->value; }

// the null branch is dead on a holder's registry
int holder_field_null_check_ok(Holder& h) {
  int* p = nullptr;
  if (h.registry->find<Core>() == nullptr) {
    return *p;
  }
  return 0;
}

// Optional is not listed: it may be absent even from a holder's registry
int holder_field_unlisted_entry_bad(Holder& h) {
  return h.registry->find<Optional>()->value;
}

// a registry passed in may be one that lacks the entry
int param_registry_bad(Ref<const Registry> registry) {
  return registry->find<Core>()->value;
}

int param_registry_reference_bad(const Registry& registry) {
  return registry.find<Core>()->value;
}

// the null check on a registry passed in keeps its early return reachable
int param_registry_null_check_bad(Ref<const Registry> registry) {
  int* p = nullptr;
  if (registry->find<Core>() == nullptr) {
    return *p;
  }
  return 0;
}

int returned_registry_bad() { return some_registry()->find<Core>()->value; }

int holder_other_field_bad(Holder& h) {
  return h.other_registry->find<Core>()->value;
}

int other_class_same_field_name_bad(OtherHolder& h) {
  return h.registry->find<Core>()->value;
}

// the listed lookup does not hide anything else on the path
int holder_field_then_null_bad(Holder& h) {
  int x = h.registry->find<Core>()->value;
  int* p = nullptr;
  return x + *p;
}

int holder_shared_ref_field_arrow_ok(Holder& h) {
  return h.shared_ref_registry->find<Core>()->value;
}

int holder_shared_ref_field_star_ok(Holder& h) {
  return (*h.shared_ref_registry).find<Core>()->value;
}

int holder_split_field_arrow_ok(Holder& h) {
  return h.split_registry->find<Core>()->value;
}

// get() is only a method: it may return another registry, as it does here
int holder_split_field_get_bad(Holder& h) {
  return h.split_registry.get()->find<Core>()->value;
}

// find_or_end never returns null, and its end() sentinel is not null either
int holder_field_end_sentinel_bad(Holder& h) {
  if (h.registry->find_or_end() == Registry::end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the call keeps one path: its impossible null return must not take the place
// of the other one
int holder_field_one_path_null_first_bad(Holder& h) {
  h.registry->find_one_path_null_first();
  int* p = nullptr;
  return *p;
}

int holder_field_one_path_null_last_bad(Holder& h) {
  h.registry->find_one_path_null_last();
  int* p = nullptr;
  return *p;
}

int holder_field_unknown_method_ok(Holder& h) {
  return h.registry->find_elsewhere()->value;
}

int param_registry_unknown_method_bad(const Registry& registry) {
  return registry.find_elsewhere()->value;
}

// the entry cannot make a method that only ever returns null return anything
// else
int holder_field_always_null_bad(Holder& h) {
  return h.registry->find_retired()->value;
}

// the call stops or returns null: its null return is all the normal paths it
// has, so it stays
int holder_field_retired_or_stop_bad(Holder& h) {
  return h.registry->find_retired_or_stop()->value;
}

// the call stops, or returns null on the one path kept for its lookup: the
// normal path must survive
int holder_field_stop_or_one_path_null_first_bad(Holder& h) {
  h.registry->find_or_stop_null_first();
  int* p = nullptr;
  return *p;
}

int holder_field_stop_or_one_path_null_last_bad(Holder& h) {
  h.registry->find_or_stop_null_last();
  int* p = nullptr;
  return *p;
}

// * gives another registry than ->
int holder_split_ops_star_bad(Holder& h) {
  return (*h.split_ops).find<Core>()->value;
}

// -> gives the holder's registry, but SplitOps's operators disagree, so neither
// is taken to give the field's registry
int FP_holder_split_ops_arrow_ok(Holder& h) {
  return h.split_ops->find<Core>()->value;
}

// get() returns the field's registry here, but as for SplitRef above nothing
// says so
int FP_holder_field_get_ok(Holder& h) {
  return h.registry.get()->find<Core>()->value;
}

// a copy of the field is not the field: the receiver is not recognised
int FP_local_copy_of_field_ok(Holder& h) {
  Ref<const Registry> registry = h.registry;
  return registry->find<Core>()->value;
}

// std::shared_ptr's operator-> is modelled, and the model does not say which
// field its result was read from
int FP_shared_ptr_field_ok(Holder& h) {
  return h.shared_registry->find<Core>()->value;
}

} // namespace receiver_field
