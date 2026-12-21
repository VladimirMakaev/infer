/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

struct node {
  int data;
  struct node* next;
};

struct holder {
  struct node* _Nullable current;
  struct node* plain;
  struct holder* _Nullable parent;
};

// declared but not defined
struct node* _Nullable lookup_node(int key);
void consume_nonnull_node(struct node* _Nonnull node);
struct node* make_node(void);
struct holder* _Nonnull ready_holder(void);
void fill_holder(struct holder* holder);
void emit(int data);
int keep_going(void);

int nullable_param_deref_bad(struct node* _Nullable node) { return node->data; }

int nullable_param_checked_ok(struct node* _Nullable node) {
  if (node == NULL) {
    return -1;
  }
  return node->data;
}

int nullable_param_early_return_ok(struct node* _Nullable node) {
  if (!node) {
    return 0;
  }
  return node->data;
}

int nullable_param_loop_ok(struct node* _Nullable node) {
  int sum = 0;
  for (struct node* n = node; n != NULL; n = n->next) {
    sum += n->data;
  }
  return sum;
}

int nullable_param_replaced_when_null_ok(struct node* _Nullable node) {
  static struct node fallback;
  if (node == NULL) {
    node = &fallback;
  }
  return node->data;
}

// the value stored into the parameter is judged by where it comes from
int nullable_param_assigned_then_deref_ok(struct node* _Nullable node) {
  node = make_node();
  return node->data;
}

int unannotated_param_deref_ok(struct node* node) { return node->data; }

int deref_node(struct node* node) { return node->data; }

int nullable_param_passed_to_callee_bad(struct node* _Nullable node) {
  return deref_node(node);
}

int nullable_param_checked_passed_to_callee_ok(struct node* _Nullable node) {
  if (node == NULL) {
    return 0;
  }
  return deref_node(node);
}

void nullable_param_passed_to_nonnull_param_bad(struct node* _Nullable node) {
  consume_nonnull_node(node);
}

int nullable_param_deref_then_checked_bad(struct node* _Nullable node) {
  int data = node->data;
  if (node == NULL) {
    return -1;
  }
  return data;
}

void nullable_param_freed_ok(struct node* _Nullable node) { free(node); }

// guards against the address of a live object exclude null

int equal_to_address_of_local_ok(struct node* _Nullable node) {
  struct node local = {25, NULL};
  if (node == &local) {
    return node->data;
  }
  return 0;
}

struct pair {
  int tag;
  struct node embedded;
};

int equal_to_address_of_member_ok(struct node* _Nullable node) {
  struct pair local = {1, {25, NULL}};
  if (node == &local.embedded) {
    return node->data;
  }
  return 0;
}

int equal_to_address_of_array_element_ok(struct node* _Nullable node) {
  struct node array[2] = {{25, NULL}, {26, NULL}};
  if (node == &array[0]) {
    return node->data;
  }
  return 0;
}

int not_equal_to_address_of_local_bad(struct node* _Nullable node) {
  struct node local = {25, NULL};
  if (node != &local) {
    return node->data;
  }
  return 0;
}

struct level1 {
  struct node n;
};

struct level2 {
  struct level1 l;
};

struct level3 {
  struct level2 l;
};

struct level4 {
  struct level3 l;
};

int equal_to_address_of_deep_member_ok(struct node* _Nullable node) {
  struct level4 local = {{{{{25, NULL}}}}};
  if (node == &local.l.l.l.n) {
    return node->data;
  }
  return 0;
}

static struct level4 global_levels;

int equal_to_address_of_global_member_ok(struct node* _Nullable node) {
  if (node == &global_levels.l.l.l.n) {
    return node->data;
  }
  return 0;
}

int equal_to_address_of_allocated_member_ok(struct node* _Nullable node) {
  struct pair* allocated = malloc(sizeof(struct pair));
  if (allocated == NULL) {
    return 0;
  }
  allocated->embedded.data = 25;
  int data = 0;
  if (node == &allocated->embedded) {
    data = node->data;
  }
  free(allocated);
  return data;
}

// the dereference is reported even though the procedure never returns

void never_returning_deref_bad(struct node* _Nullable node) {
  for (;;) {
    emit(node->data);
  }
}

void never_returning_checked_ok(struct node* _Nullable node) {
  if (node == NULL) {
    return;
  }
  for (;;) {
    emit(node->data);
  }
}

void guarded_unknown_condition_loop_ok(struct node* _Nullable node) {
  if (node == NULL) {
    return;
  }
  while (keep_going()) {
    emit(node->data);
  }
}

void unguarded_unknown_condition_loop_bad(struct node* _Nullable node) {
  while (keep_going()) {
    emit(node->data);
  }
}

int guarded_bounded_loop_ok(struct node* _Nullable node, int n) {
  if (node == NULL) {
    return 0;
  }
  int sum = 0;
  for (int i = 0; i < n; i++) {
    sum += node->data;
  }
  return sum;
}

void never_returning_field_bad(struct holder* holder) {
  for (;;) {
    emit(holder->current->data);
  }
}

int nullable_field_deref_bad(struct holder* holder) {
  return holder->current->data;
}

int nullable_field_of_struct_param_bad(struct holder holder) {
  return holder.current->data;
}

int nullable_field_of_nullable_field_bad(struct holder* holder) {
  if (holder->parent == NULL) {
    return 0;
  }
  return holder->parent->current->data;
}

int nullable_field_checked_ok(struct holder* holder) {
  if (holder->current == NULL) {
    return -1;
  }
  return holder->current->data;
}

int unannotated_field_deref_ok(struct holder* holder) {
  return holder->plain->data;
}

int nullable_field_written_then_read_ok(struct holder* holder) {
  static struct node fallback;
  holder->current = &fallback;
  return holder->current->data;
}

// a value that the function stores into the field itself is judged by where it
// comes from
int nullable_field_assigned_then_read_ok(struct holder* holder) {
  holder->current = make_node();
  return holder->current->data;
}

int nullable_field_through_alias_bad(struct holder* holder) {
  struct node** slot = &holder->current;
  return (*slot)->data;
}

int nullable_field_assigned_through_alias_ok(struct holder* holder) {
  struct node** slot = &holder->current;
  *slot = make_node();
  return holder->current->data;
}

// copying the value into another holder leaves the field it was read from as
// it was
int nullable_field_copied_to_other_field_bad(struct holder* source,
                                             struct holder* target) {
  target->current = source->current;
  return source->current->data;
}

int nullable_field_copied_in_one_branch_bad(struct holder* source,
                                            struct holder* target,
                                            int copy) {
  if (copy) {
    target->current = source->current;
  }
  return source->current->data;
}

void nullable_field_freed_ok(struct holder* holder) {
  free(holder->current);
  holder->current = NULL;
}

static struct holder global_holder;

int nullable_field_of_global_bad(void) { return global_holder.current->data; }

int nullable_field_of_returned_object_bad(void) {
  return ready_holder()->current->data;
}

int nullable_field_of_returned_object_checked_ok(void) {
  struct holder* holder = ready_holder();
  if (holder->current == NULL) {
    return 0;
  }
  return holder->current->data;
}

int nullable_field_filled_by_unknown_call_bad(void) {
  struct holder holder;
  fill_holder(&holder);
  return holder.current->data;
}

int nullable_field_filled_by_unknown_call_checked_ok(void) {
  struct holder holder;
  fill_holder(&holder);
  if (holder.current == NULL) {
    return 0;
  }
  return holder.current->data;
}

// nullability written in a typedef counts for parameters and fields

typedef struct node* _Nullable optional_node;

struct optional_holder {
  optional_node current;
};

int nullable_typedef_param_deref_bad(optional_node node) { return node->data; }

int nullable_typedef_param_checked_ok(optional_node node) {
  return node != NULL ? node->data : 0;
}

int nullable_typedef_field_deref_bad(struct optional_holder* holder) {
  return holder->current->data;
}

int nullable_typedef_field_checked_ok(struct optional_holder* holder) {
  return holder->current != NULL ? holder->current->data : 0;
}

// true positive control: a null constant is dereferenced, with or without the
// annotations
int null_constant_deref_bad(void) {
  struct node* node = NULL;
  return node->data;
}

// defined functions whose returned pointer is declared non-null: their
// summaries are applied as they are, so a null they can return still reaches
// the callers

struct node* _Nonnull get_node_nonnull(int key) { return lookup_node(key); }

struct node* get_node_returns_nonnull(int key) __attribute__((returns_nonnull));

struct node* get_node_returns_nonnull(int key) { return lookup_node(key); }

struct node* get_node_unannotated(int key) { return lookup_node(key); }

int defined_nonnull_return_of_nullable_deref_bad(int key) {
  return get_node_nonnull(key)->data;
}

int defined_returns_nonnull_of_nullable_deref_bad(int key) {
  return get_node_returns_nonnull(key)->data;
}

int defined_unannotated_return_deref_bad(int key) {
  return get_node_unannotated(key)->data;
}

static struct node storage = {42, NULL};

struct node* _Nonnull pick_node(int exists) {
  if (exists) {
    return &storage;
  }
  return NULL;
}

int defined_nonnull_null_branch_leak_bad(int exists) {
  struct node* node = pick_node(exists);
  if (node == NULL) {
    int* leaked = malloc(sizeof(*leaked));
    if (leaked != NULL) {
      *leaked = 17;
    }
    return -1;
  }
  return node->data;
}

struct node* _Nonnull get_storage(void) { return &storage; }

int defined_nonnull_return_deref_ok(void) { return get_storage()->data; }

// the declaration cannot hold here: every path of the body returns null
struct node* _Nonnull get_node_always_null(void) { return NULL; }

int defined_nonnull_always_null_deref_bad(void) {
  return get_node_always_null()->data;
}
