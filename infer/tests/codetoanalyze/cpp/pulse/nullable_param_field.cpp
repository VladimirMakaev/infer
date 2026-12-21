/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace nullable_param_field {

struct Node {
  int x;
};

// declared but not defined
Node* _Nullable lookup(int key);

class Widget {
 public:
  int nullable_member_deref_bad() { return child_->x; }

  int nullable_member_checked_ok() {
    if (child_ == nullptr) {
      return 0;
    }
    return child_->x;
  }

  int unannotated_member_deref_ok() { return sibling_->x; }

  void nullable_member_deleted_ok() {
    delete child_;
    child_ = nullptr;
  }

  int nullable_member_assigned_then_read_ok(Node* node) {
    child_ = node;
    return child_->x;
  }

  int nullable_param_of_method_deref_bad(Node* _Nullable node) {
    return node->x;
  }

 private:
  Node* _Nullable child_;
  Node* sibling_;
};

struct Holder {
  Node* _Nullable current;
  Node* plain;
};

int nullable_field_of_reference_deref_bad(Holder& holder) {
  return holder.current->x;
}

int nullable_param_deref_bad(Node* _Nullable node) { return node->x; }

int nullable_param_checked_ok(Node* _Nullable node) {
  return node != nullptr ? node->x : 0;
}

int unannotated_param_deref_ok(Node* node) { return node->x; }

int nullable_param_captured_by_reference_bad(Node* _Nullable node) {
  return [&node] { return node->x; }();
}

int nullable_param_captured_by_value_bad(Node* _Nullable node) {
  return [node] { return node->x; }();
}

int nullable_param_captured_and_checked_ok(Node* _Nullable node) {
  return [node] { return node != nullptr ? node->x : 0; }();
}

int nullable_field_bound_to_reference_bad(Holder& holder) {
  Node* _Nullable& current = holder.current;
  return current->x;
}

int equal_to_address_of_local_ok(Node* _Nullable node) {
  Node local{25};
  if (node == &local) {
    return node->x;
  }
  return 0;
}

// declared but not defined
Holder& ready_holder();

int nullable_field_of_returned_reference_bad() {
  return ready_holder().current->x;
}

// nullability written in a type alias counts for parameters and fields

using OptionalNode = Node* _Nullable;

struct OptionalHolder {
  OptionalNode current;
};

int nullable_alias_param_deref_bad(OptionalNode node) { return node->x; }

int nullable_alias_param_checked_ok(OptionalNode node) {
  return node != nullptr ? node->x : 0;
}

int nullable_alias_field_deref_bad(const OptionalHolder& holder) {
  return holder.current->x;
}

// defined functions whose returned pointer is declared non-null: their
// summaries are applied as they are, so a null they can return still reaches
// the callers

Node* _Nonnull get_nonnull(int key) { return lookup(key); }

[[gnu::returns_nonnull]] Node* get_returns_nonnull(int key) {
  return lookup(key);
}

Node* get_unannotated(int key) { return lookup(key); }

class Registry {
 public:
  Node* _Nonnull get(int key) const { return lookup(key); }
};

int defined_nonnull_return_of_nullable_deref_bad(int key) {
  return get_nonnull(key)->x;
}

int defined_returns_nonnull_of_nullable_deref_bad(int key) {
  return get_returns_nonnull(key)->x;
}

int defined_nonnull_method_of_nullable_deref_bad(const Registry& registry) {
  return registry.get(1)->x;
}

int defined_unannotated_return_deref_bad(int key) {
  return get_unannotated(key)->x;
}

// the declaration cannot hold here: every path of the body returns null
Node* _Nonnull get_always_null() { return nullptr; }

int defined_nonnull_always_null_deref_bad() { return get_always_null()->x; }

} // namespace nullable_param_field
