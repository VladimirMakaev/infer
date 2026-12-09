/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <string_view>

// Reading a character must not hide a later error in the same procedure.
namespace string_first_character {

struct Obj {
  int x;
};

Obj* _Nullable find(const char* key);

int first_char_then_deref_bad(const std::string& s) {
  if (s[0] != '.') {
  }
  return find(s.c_str())->x;
}

int first_char_then_check_ok(const std::string& s) {
  if (s[0] != '.') {
  }
  Obj* obj = find(s.c_str());
  if (obj == nullptr) {
    return 0;
  }
  return obj->x;
}

int second_char_then_deref_bad(const std::string& s) {
  if (s[1] != '.') {
  }
  return find(s.c_str())->x;
}

int any_char_then_deref_bad(const std::string& s, size_t i) {
  if (s[i] != '.') {
  }
  return find(s.c_str())->x;
}

int size_then_deref_bad(const std::string& s) {
  if (s.size() != 3) {
  }
  return find(s.c_str())->x;
}

int no_char_then_deref_bad(const std::string& s) { return find(s.c_str())->x; }

// The index is proved zero only after the access. The element and the buffer
// are already two separate cells then, so the branch is dropped as infeasible.
int FN_index_then_zero_bad(const std::string& s, size_t i) {
  if (s[i] != '.') {
  }
  if (i == 0) {
    return find(s.c_str())->x;
  }
  return 0;
}

// The first character reached through the string and through its raw data
// pointer is one object, in either order.
int first_char_then_raw_subscript_address_ok(std::string& s) {
  const char* data = s.data();
  if (&s[0] != &data[0]) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int raw_subscript_then_first_char_address_ok(std::string& s) {
  const char* data = s.data();
  const char* raw = &data[0];
  if (&s[0] != raw) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

#if __cplusplus >= 201703L
int view_first_char_then_deref_bad(std::string_view v) {
  if (v[0] != '.') {
  }
  return find(v.data())->x;
}

int view_first_char_then_raw_write_bad() {
  char buf[4];
  char* data = buf;
  std::string_view v(data, 4);
  const char* p = &v[0];
  *data = 'b';
  data[0] = 'a';
  if (*p == 'a') {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int view_first_char_then_raw_write_ok() {
  char buf[4];
  char* data = buf;
  std::string_view v(data, 4);
  const char* p = &v[0];
  *data = 'b';
  data[0] = 'a';
  if (*p == 'b') {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int view_first_char_address_matches_raw_ok(const char* data) {
  std::string_view v(data, 4);
  if (&v[0] != &data[0] || &v[0] != &*data) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The same through calls: the first character a callee returns is the one the
// caller reaches through the raw data pointer, whichever comes first.
static char* view_first_char(char* data) {
  return const_cast<char*>(&std::string_view(data, 4)[0]);
}

int callee_first_char_then_raw_write_bad() {
  std::string s("four");
  char* data = s.data();
  char* first = view_first_char(data);
  *first = 'b';
  data[0] = 'a';
  if (*first == 'a') {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int callee_first_char_then_raw_write_ok() {
  std::string s("four");
  char* data = s.data();
  char* first = view_first_char(data);
  *first = 'b';
  data[0] = 'a';
  if (*first == 'b') {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int raw_address_equals_callee_first_char_bad(char* data) {
  char* raw = &data[0];
  if (raw == view_first_char(data)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int raw_address_equals_callee_first_char_ok(char* data) {
  char* raw = &data[0];
  if (raw != view_first_char(data)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int raw_address_then_callee_first_char_write_bad(char* data) {
  char* raw = &data[0];
  char* first = view_first_char(data);
  *first = 'b';
  *raw = 'a';
  if (*first == 'a') {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int raw_address_then_callee_first_char_write_ok(char* data) {
  char* raw = &data[0];
  char* first = view_first_char(data);
  *first = 'b';
  *raw = 'a';
  if (*first == 'b') {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

static char* maybe_view_first_char(char* data, bool view) {
  if (view) {
    return const_cast<char*>(&std::string_view(data, 4)[0]);
  }
  return &data[0];
}

int raw_address_then_conditional_callee_write_ok(char* data, bool view) {
  char* raw = &data[0];
  char* first = maybe_view_first_char(data, view);
  *first = 'b';
  *raw = 'a';
  if (*first != 'a') {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

} // namespace string_first_character
