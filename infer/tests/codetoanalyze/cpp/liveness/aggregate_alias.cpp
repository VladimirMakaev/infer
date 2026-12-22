/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace aggregate_alias {
struct Plain;
void release(int);
void release_ptr(int*);
void release_all(int**);
void use_object(const void*);
void read_saved_object();
void read_slot(int* const*);
void unrelated_call();
void replace_value(Plain*, int*);

struct RefGuard {
  int& value;
  ~RefGuard() { release(value); }
};

struct PtrGuard {
  int* value;
  ~PtrGuard() { release(*value); }
};

struct NullableGuard {
  int* value = nullptr;
  ~NullableGuard() {
    if (value)
      release(*value);
  }
};

struct Outer {
  RefGuard inner;
};

struct Plain {
  int* value;
};

struct Pair {
  int* left;
  int* right;
};

struct PointerHolder {
  int** value;
};

struct Unrelated {
  ~Unrelated() { release(0); }
};

struct HoldsWithoutReading {
  int& value;
  ~HoldsWithoutReading() { release(0); }
};

struct ArrayGuard {
  int* cells[2];
  ~ArrayGuard() {
    release(*cells[0]);
    release(*cells[1]);
  }
};

struct Initialized {
  int* value;
  Initialized() : value(nullptr) {}
  ~Initialized() { release(*value); }
};

struct Published;
Published* published_guard;

struct Published {
  int* value;
  Published() { published_guard = this; }
  ~Published() { release(*value); }
};

const void* saved_object;

static void read_right(const Pair& pair) { release(*pair.right); }

static void overwrite_then_read_left(const Pair& pair) {
  *pair.left = 7;
  release(*pair.left);
}

static void retarget_published(int* value) { published_guard->value = value; }

void reference_guard_ok(int n) {
  int current = 0;
  RefGuard guard{current};
  current = n;
}

void pointer_guard_ok(int n) {
  int current = 0;
  PtrGuard guard{&current};
  current = n;
}

void field_assigned_guard_ok(int n) {
  int current = 0;
  NullableGuard guard;
  guard.value = &current;
  current = n;
}

void assigned_through_pointer_ok(int n) {
  int current = 0;
  NullableGuard guard;
  NullableGuard* pointer = &guard;
  pointer->value = &current;
  current = n;
}

void nested_guard_ok(int n) {
  int current = 0;
  Outer outer{{current}};
  current = n;
}

void element_held_by_guard_ok(int n) {
  int current = 0;
  int other = 7;
  ArrayGuard guard{{&other, &current}};
  current = n;
}

void non_publishing_constructor_ok(int n) {
  int current = 0;
  Initialized guard;
  guard.value = &current;
  current = n;
}

void retargeted_through_pointer_ok(int n) {
  int original = 0;
  int replacement = 7;
  PtrGuard guard{&original};
  PtrGuard* pointer = &guard;
  pointer->value = &replacement;
  replacement = n;
}

void kept_across_unrelated_call_ok(int n) {
  int current = 0;
  PtrGuard guard{&current};
  unrelated_call();
  current = n;
}

int escape_on_one_branch_ok(bool choose, int n) {
  int current = 0;
  int other = 7;
  int* pointer;
  if (choose) {
    pointer = &other;
    PointerHolder holder{&pointer};
    use_object(&holder);
  } else {
    pointer = &current;
  }
  unrelated_call();
  current = n;
  return *pointer;
}

void no_guard_bad(int n) {
  int current = 0;
  current = n;
}

void unrelated_guard_bad(int n) {
  int current = 0;
  Unrelated guard;
  current = n;
}

void other_local_held_bad(int n) {
  int current = 0;
  int other = 0;
  RefGuard guard{other};
  current = n;
}

void overwritten_before_destructor_bad(int n, int m) {
  int current = 0;
  RefGuard guard{current};
  current = n;
  current = m;
}

void store_after_guard_scope_bad(int n) {
  int current = 0;
  {
    RefGuard guard{current};
  }
  current = n;
}

void store_after_call_bad(int n) {
  int current = 0;
  Plain plain{&current};
  use_object(&plain);
  current = n;
}

void reassigned_field_bad(int n) {
  int original = 0;
  int replacement = 7;
  PtrGuard guard{&original};
  guard.value = &replacement;
  original = n;
}

void cleared_field_bad(int n) {
  int current = 0;
  NullableGuard guard;
  guard.value = &current;
  guard.value = nullptr;
  current = n;
}

void sibling_field_bad(int n) {
  int left = 0;
  int right = 7;
  Pair pair{&left, &right};
  left = n;
  read_slot(&pair.right);
}

void retargeted_through_pointer_bad(int n) {
  int original = 0;
  int replacement = 7;
  PtrGuard guard{&original};
  PtrGuard* pointer = &guard;
  pointer->value = &replacement;
  original = n;
}

void retargeted_through_field_pointer_bad(int n) {
  int original = 0;
  int replacement = 7;
  PtrGuard guard{&original};
  int** slot = &guard.value;
  *slot = &replacement;
  original = n;
}

void whole_object_replaced_bad(int n) {
  int original = 0;
  int replacement = 7;
  Plain plain{&original};
  plain = Plain{&replacement};
  original = n;
  use_object(&plain);
}

void replaced_by_callee_bad(int n) {
  int original = 0;
  int replacement = 7;
  Plain plain{&original};
  replace_value(&plain, &replacement);
  original = n;
  use_object(&plain);
}

void retargeted_on_one_branch_bad(bool choose, int n) {
  int original = 0;
  int replacement = 7;
  PtrGuard guard{&original};
  if (choose) {
    guard.value = &replacement;
    original = n;
  }
}

void other_element_bad(int n) {
  int original = 0;
  int replacement = 7;
  int* cells[2] = {&original, &replacement};
  original = n;
  read_slot(&cells[1]);
}

void sibling_through_pointer_bad(int n) {
  int left = 0;
  int right = 7;
  Pair pair{&left, &right};
  int** slot = &pair.right;
  left = n;
  read_slot(slot);
}

void retargeted_after_publication_bad(int n) {
  int original = 0;
  int replacement = 7;
  Plain plain{&original};
  saved_object = &plain;
  plain.value = &replacement;
  original = n;
  read_saved_object();
  saved_object = nullptr;
}

void element_replaced_bad(int n) {
  int original = 0;
  int other = 7;
  int replacement = 7;
  ArrayGuard guard{{&original, &other}};
  guard.cells[0] = &replacement;
  original = n;
}

void sibling_read_by_callee_bad(int n) {
  int left = 0;
  int right = 7;
  Pair pair{&left, &right};
  left = n;
  read_right(pair);
}

void overwritten_by_callee_before_read_bad(int n) {
  int left = 0;
  int right = 7;
  Pair pair{&left, &right};
  left = n;
  overwrite_then_read_left(pair);
}

void retargeted_through_published_this_bad(int n) {
  int original = 0;
  int replacement = 7;
  Published guard;
  guard.value = &original;
  original = n;
  retarget_published(&replacement);
}

// The destructor never reads [current], but only its body tells this guard apart from the one in
// [reference_guard_ok]. Revisit if liveness ever reads callee bodies.
void FN_holds_without_reading_bad(int n) {
  int current = 0;
  HoldsWithoutReading guard{current};
  current = n;
}

// Loads through a field or an element do not see the address stored there.
int FP_load_through_field_ok(int n) {
  int current = 0;
  Plain plain;
  plain.value = &current;
  current = n;
  return *plain.value;
}

void FP_load_through_element_ok(int n) {
  int current = 0;
  int* cells[1] = {&current};
  current = n;
  release_ptr(cells[0]);
}

// Only a field that holds the address on every path is read: here it does on one path only.
void FP_assigned_on_one_branch_ok(bool choose, int n) {
  int current = 0;
  NullableGuard guard;
  if (choose)
    guard.value = &current;
  current = n;
}

// Once its address escapes, the aggregate's fields are no longer followed.
void FP_escaped_aggregate_ok(int n) {
  int current = 0;
  Plain plain{&current};
  saved_object = &plain;
  current = n;
  read_saved_object();
}

// Only the aggregate's own destructor reads what its fields hold, not a call given the aggregate.
void FP_passed_to_call_ok(int n) {
  int current = 0;
  Plain plain{&current};
  current = n;
  use_object(&plain);
}

void FP_read_by_callee_ok(int n) {
  int left = 0;
  int right = 7;
  Pair pair{&left, &right};
  right = n;
  read_right(pair);
}

// A constructor that keeps the object's address stops the tracking of its fields.
void FP_publishing_constructor_ok(int n) {
  int current = 0;
  Published guard;
  guard.value = &current;
  current = n;
}
} // namespace aggregate_alias
