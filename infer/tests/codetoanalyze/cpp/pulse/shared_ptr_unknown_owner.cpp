/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

// A shared_ptr returned by a function without a body may share its object with owners that the
// function keeps. Destroying the last copy that the analysis sees then does not delete the object,
// and a pointer into it stays valid.

namespace shared_ptr_unknown_owner {

struct Entry {
  virtual ~Entry() {}
};

template <typename T>
struct Typed : Entry {
  T data{};
};

// keeps the entries it hands out; [find] has no body
struct Store {
  std::shared_ptr<const Entry> find(int key) const;

  template <typename T>
  std::shared_ptr<const T> find_as(int key) const {
    return std::dynamic_pointer_cast<const T>(find(key));
  }
};

// creates a new entry on each call and keeps no owner of it
struct Factory {
  std::shared_ptr<const Entry> find(int key) const {
    return std::make_shared<Typed<int>>();
  }

  template <typename T>
  std::shared_ptr<const T> find_as(int key) const {
    return std::dynamic_pointer_cast<const T>(find(key));
  }
};

template <typename Source>
struct Reader {
  const Source* source;

  template <typename T>
  std::shared_ptr<const T> find_typed(int key) const {
    return source->template find_as<T>(key);
  }

  // the copy in [typed] is destroyed on return
  template <typename T>
  const T* try_get(int key) const {
    const auto typed = find_typed<Typed<T>>(key);
    return typed == nullptr ? nullptr : &typed->data;
  }
};

int read_through_cast_of_unknown_result_ok(const Reader<Store>& reader) {
  const int* value = reader.try_get<int>(1);
  return value == nullptr ? 0 : *value;
}

// TP control: the same path, but the copy in [try_get] is the only owner of the entry
int read_through_cast_of_new_result_bad(const Reader<Factory>& reader) {
  const int* value = reader.try_get<int>(1);
  return value == nullptr ? 0 : *value;
}

struct PlainStore {
  std::shared_ptr<const Typed<int>> find(int key) const;
};

const int* try_get_plain(const PlainStore& store, int key) {
  const auto typed = store.find(key);
  return typed == nullptr ? nullptr : &typed->data;
}

int read_unknown_result_ok(const PlainStore& store) {
  const int* value = try_get_plain(store, 1);
  return value == nullptr ? 0 : *value;
}

// the program checks that it holds the only owner, so the object dies with it
int read_after_checked_only_owner_bad(const PlainStore& store) {
  const int* value = nullptr;
  {
    const auto typed = store.find(1);
    if (typed == nullptr || typed.use_count() != 1) {
      return 0;
    }
    value = &typed->data;
  }
  return *value;
}

// the same with a bound: an owner count that is not 2 or more is 1
int read_after_bounded_only_owner_bad(const PlainStore& store) {
  auto typed = store.find(1);
  if (typed == nullptr || typed.use_count() > 1) {
    return 0;
  }
  const Typed<int>* object = typed.get();
  typed.reset();
  return object->data;
}

int read_after_strictly_bounded_only_owner_bad(const PlainStore& store) {
  auto typed = store.find(1);
  if (typed == nullptr || !(typed.use_count() < 2)) {
    return 0;
  }
  const Typed<int>* object = typed.get();
  typed.reset();
  return object->data;
}

void release(std::shared_ptr<const Typed<int>>& owner) { owner.reset(); }

// the count of a parameter comes from the caller, which knows that it gave up the only owner
int read_after_callee_releases_only_owner_bad() {
  std::shared_ptr<const Typed<int>> owner = std::make_shared<Typed<int>>();
  const Typed<int>* object = owner.get();
  release(owner);
  return object->data;
}

struct Widget {
  virtual ~Widget();
  void set(int value);
};

// keeps the widget it hands out; [widget] has no body
struct UnknownHolder {
  std::shared_ptr<Widget> widget() const;
};

// the temporary returned by [widget] is destroyed at the end of the full-expression, but the
// holder may keep an owner of its own, so the widget can still be alive
void set_through_temporary_of_unknown_getter_ok(const UnknownHolder* holder,
                                                bool on) {
  Widget* widget = holder ? holder->widget().get() : nullptr;
  if (widget && on) {
    widget->set(1);
  }
}

// the getter copies a member, which keeps the widget alive
struct MemberHolder {
  std::shared_ptr<Widget> widget_;
  std::shared_ptr<Widget> widget() const { return widget_; }
};

void set_through_temporary_of_member_copy_ok(const MemberHolder* holder,
                                             bool on) {
  Widget* widget = holder ? holder->widget().get() : nullptr;
  if (widget && on) {
    widget->set(1);
  }
}

// TP control: the getter creates the only owner, so the widget dies with the temporary
struct NewHolder {
  std::shared_ptr<Widget> widget() const { return std::make_shared<Widget>(); }
};

void set_through_temporary_of_new_widget_bad(const NewHolder* holder, bool on) {
  Widget* widget = holder ? holder->widget().get() : nullptr;
  if (widget && on) {
    widget->set(1);
  }
}

} // namespace shared_ptr_unknown_owner
