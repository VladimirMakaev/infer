/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace bounded_array_reads {
extern unsigned fresh_unsigned();
extern int fresh_signed();
extern void rewrite(const char**);

int masked_all_nonnull_ok() {
  const char* rows[] = {"a", "b"};
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int modulo_all_nonnull_ok() {
  const char* rows[] = {"a", "b"};
  if (rows[fresh_unsigned() % 2]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int compared_all_nonnull_ok() {
  const char* rows[] = {"a", "b"};
  int i = fresh_signed();
  if (i < 0 || i >= 2) {
    return 0;
  }
  if (rows[i]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int null_outside_selected_range_ok() {
  const char* rows[] = {"a", "b", nullptr};
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int null_in_selected_range_bad() {
  const char* rows[] = {"a", nullptr};
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

struct Row {
  const char* text;
  int result;
};

int struct_field_all_nonnull_ok() {
  Row rows[] = {{"a", -1}, {"b", -1}};
  if (rows[fresh_unsigned() & 1].text) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int other_field_written_ok() {
  Row rows[] = {{"a", -1}, {"b", -1}};
  rows[fresh_unsigned() & 1].result = fresh_signed();
  if (rows[fresh_unsigned() & 1].text) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int constant_null_store_bad() {
  const char* rows[] = {"a", "b"};
  rows[0] = nullptr;
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int symbolic_null_store_bad() {
  const char* rows[] = {"a", "b"};
  rows[fresh_unsigned() & 1] = nullptr;
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int alias_null_store_bad() {
  const char* rows[] = {"a", "b"};
  const char** alias = &rows[fresh_unsigned() & 1];
  *alias = nullptr;
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int unknown_call_bad() {
  const char* rows[] = {"a", "b"};
  rewrite(rows);
  if (rows[fresh_unsigned() & 1]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int unbounded_index_control() {
  const char* rows[] = {"a", "b"};
  if (rows[fresh_signed()]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int negative_modulo_control() {
  const char* rows[] = {"a", "b"};
  if (rows[fresh_signed() % 2]) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

struct Node {
  int value;
  int* text;
};

int reread_after_delete_bad(Node* first, Node* second) {
  if (!first || !second) {
    return 0;
  }
  Node* rows[] = {first, second};
  unsigned i = fresh_unsigned() & 1;
  delete rows[i];
  return rows[i]->value;
}

int reread_after_field_store_bad(Node* first, Node* second) {
  if (!first || !second) {
    return 0;
  }
  Node* rows[] = {first, second};
  unsigned i = fresh_unsigned() & 1;
  rows[i]->text = nullptr;
  return *rows[i]->text;
}
} // namespace bounded_array_reads
int store_then_reread_bad(unsigned input) {
  const char* items[] = {"first", "second"};
  const char* saved = items[input & 1];
  items[0] = nullptr;
  const char* current = items[input & 1];
  if (current) {
    return saved[0];
  }
  return current[0];
}

int unrelated_store_then_reread_ok(unsigned input) {
  const char* items[] = {"first", "second"};
  const char* other[] = {"third", "fourth"};
  const char* saved = items[input & 1];
  other[0] = nullptr;
  return items[input & 1][0] + saved[0] + other[1][0];
}


namespace bounded_array_reads {
int held_element_alias_bad(unsigned input) {
  const char* rows[] = {"first", "second"};
  unsigned k = input & 1;
  const char* saved = rows[k];
  const char** slot = &rows[k];
  rows[0] = "third";
  *slot = nullptr;
  return rows[k][0] + (saved ? 0 : 1);
}

int held_element_reference_bad(unsigned input) {
  const char* rows[] = {"first", "second"};
  unsigned k = input & 1;
  const char* saved = rows[k];
  auto& slot = rows[k];
  rows[0] = "third";
  slot = nullptr;
  return rows[k][0] + (saved ? 0 : 1);
}

const char* pick_row(const char** rows, unsigned input) {
  return rows[input & 1];
}

int callee_proof_then_store_bad(unsigned input) {
  const char* rows[] = {"first", "second"};
  const char* saved = pick_row(rows, input);
  rows[0] = nullptr;
  const char* current = rows[input & 1];
  if (current) {
    return saved[0];
  }
  return current[0];
}
} // namespace bounded_array_reads

namespace bounded_array_reads {
void touch_nothing() {}

int caller_proof_survives_call_bad(unsigned input) {
  const char* rows[] = {"first", "second"};
  const char* saved = rows[input & 1];
  touch_nothing();
  rows[0] = nullptr;
  const char* current = rows[input & 1];
  if (current) {
    return saved[0];
  }
  return current[0];
}

const char* fill_and_pick(const char** rows, unsigned input) {
  rows[0] = "first";
  rows[1] = "second";
  return rows[input & 1];
}

int callee_fill_proof_then_store_bad(unsigned input) {
  const char* rows[2];
  const char* saved = fill_and_pick(rows, input);
  rows[0] = nullptr;
  const char* current = rows[input & 1];
  if (current) {
    return saved[0];
  }
  return current[0];
}
} // namespace bounded_array_reads
