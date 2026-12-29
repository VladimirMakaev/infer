/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdlib>
#include <cstring>
#include <string>
#include <string_view>

namespace string_view {

std::string make_string();

char view_of_temporary_string_bad() {
  std::string_view sv = make_string();
  return *sv.data();
}

char view_outlives_string_bad() {
  std::string_view sv;
  {
    std::string s = "blah";
    sv = s;
  }
  return *sv.data();
}

char copy_of_view_outlives_string_bad() {
  const char* p;
  {
    std::string s = "blah";
    std::string_view sv = s;
    std::string_view copy(sv);
    p = copy.data();
  }
  return *p;
}

std::string_view view_of(const std::string& s) { return s; }

char view_returned_from_callee_bad() {
  std::string_view sv = view_of(make_string());
  return *sv.data();
}

char deref_view(std::string_view sv) { return *sv.data(); }

char pass_view_of_destroyed_string_bad() {
  std::string_view sv;
  {
    std::string s = "blah";
    sv = s;
  }
  return deref_view(sv);
}

char pass_view_of_temporary_ok() { return deref_view(make_string()); }

char view_of_string_then_append_bad(std::string& s) {
  std::string_view sv = s;
  s.append(1000, 'x');
  return *sv.data();
}

char view_of_freed_buffer_bad() {
  char* buf = (char*)malloc(16);
  if (buf == nullptr) {
    return 0;
  }
  strcpy(buf, "abc");
  std::string_view sv(buf);
  free(buf);
  return *sv.data();
}

char view_with_size_of_deleted_array_bad() {
  char* buf = new char[16];
  buf[0] = 'a';
  std::string_view sv(buf, 1);
  delete[] buf;
  return *sv.data();
}

void view_data_is_string_data_ok(const std::string& s) {
  std::string_view sv = s;
  if (s.data() != sv.data()) {
    int* q = nullptr;
    *q = 42;
  }
}

void view_data_is_char_ptr_ok(const char* p) {
  std::string_view sv(p);
  if (sv.data() != p) {
    int* q = nullptr;
    *q = 42;
  }
}

void view_with_size_data_is_char_ptr_ok(const char* p, size_t n) {
  std::string_view sv(p, n);
  std::string_view copy = sv;
  if (copy.data() != p) {
    int* q = nullptr;
    *q = 42;
  }
}

char view_of_live_string_ok() {
  std::string s = "blah";
  std::string_view sv = s;
  std::string_view copy = sv;
  return *copy.data();
}

char view_of_literal_ok() {
  std::string_view sv = "abc";
  return *sv.data();
}

wchar_t wide_view_of_literal_ok() {
  std::wstring_view sv = L"abc";
  return *sv.data();
}

void string_from_view_keeps_length_ok() {
  std::string_view sv = "abc";
  std::string s(sv);
  if (s.length() != 3) {
    int* q = nullptr;
    *q = 42;
  }
}

void string_from_view_with_size_keeps_length_ok(const char* p) {
  std::string_view sv(p, 3);
  std::string s(sv);
  if (s.length() != 3) {
    int* q = nullptr;
    *q = 42;
  }
}

// a default-constructed view is empty and its data() is null

char default_view_data_deref_bad() {
  std::string_view sv;
  return *sv.data();
}

char deref_char(const char* p) { return *p; }

char default_view_data_deref_in_callee_bad() {
  std::string_view sv;
  return deref_char(sv.data());
}

char pass_default_view_bad() {
  std::string_view sv;
  return deref_view(sv);
}

std::string_view no_view() { return {}; }

char returned_default_view_data_deref_bad() { return *no_view().data(); }

char default_view_index_zero_bad() {
  std::string_view sv;
  return sv[0];
}

char default_view_index_one_bad() {
  std::string_view sv;
  return sv[1];
}

char default_view_index_bad(size_t i) {
  std::string_view sv;
  return sv[i];
}

struct Field {
  std::string_view name;
  std::string_view value;
};

char default_member_view_data_deref_bad() {
  Field f;
  return *f.value.data();
}

void use_int(int);

// a literal 0 elsewhere marks the zero shared by every null of the path
char int_zero_then_default_view_data_deref_bad() {
  int k = 0;
  use_int(k);
  std::string_view sv;
  return *sv.data();
}

char default_view_then_int_zero_data_deref_bad() {
  std::string_view sv;
  int k = 0;
  use_int(k);
  return *sv.data();
}

// a null pointer given to a view, and a branch where data() is null
char null_pointer_view_data_deref_bad() {
  std::string_view sv(nullptr, 0);
  return *sv.data();
}

void default_view_data_is_null_bad() {
  std::string_view sv;
  if (sv.data() == nullptr) {
    int* q = nullptr;
    *q = 42;
  }
}

// removing nothing keeps the null data() and the rest of the path
char default_view_remove_prefix_zero_bad() {
  std::string_view sv;
  sv.remove_prefix(0);
  return *sv.data();
}

char default_view_substr_zero_bad() {
  std::string_view sv;
  return *sv.substr(0).data();
}

void null_deref_after_remove_prefix_zero_bad() {
  std::string_view sv;
  sv.remove_prefix(0);
  int* p = nullptr;
  *p = 42;
}

void null_deref_after_substr_zero_bad() {
  std::string_view sv;
  sv.substr(0);
  int* p = nullptr;
  *p = 42;
}

char literal_empty_view_remove_prefix_zero_ok() {
  std::string_view sv("");
  sv.remove_prefix(0);
  return *sv.data();
}

// a size check lets only n == 0 through, so data() stays null
char default_view_guarded_remove_prefix_ok(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 'x';
  }
  sv.remove_prefix(n);
  const char* data = sv.data();
  return data ? *data : 'x';
}

int null_deref_after_guarded_remove_prefix_bad(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 0;
  }
  sv.remove_prefix(n);
  const char* data = sv.data();
  if (data && *data == 'x') {
    return 1;
  }
  int* p = nullptr;
  return *p;
}

int use_after_delete_after_guarded_remove_prefix_bad(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 0;
  }
  sv.remove_prefix(n);
  const char* data = sv.data();
  if (data && *data == 'x') {
    return 1;
  }
  int* p = new int(42);
  delete p;
  return *p;
}

int use_after_delete_after_guarded_substr_bad(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 0;
  }
  std::string_view rest = sv.substr(n);
  int* p = new int(42);
  delete p;
  return *p;
}

// the size check leaves only n == 0, so the view stays empty for any n
int default_view_guarded_remove_prefix_size_ok(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 0;
  }
  sv.remove_prefix(n);
  if (n != 0 && sv.size() == 0) {
    int* p = new int(42);
    delete p;
    return *p;
  }
  return 0;
}

int default_view_guarded_substr_size_ok(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 0;
  }
  std::string_view rest = sv.substr(n);
  if (n != 0 && rest.size() == 0) {
    int* p = new int(42);
    delete p;
    return *p;
  }
  return 0;
}

int default_view_guarded_remove_prefix_loop_ok(size_t n) {
  std::string_view sv;
  if (n > sv.size()) {
    return 0;
  }
  sv.remove_prefix(n);
  int sum = 0;
  for (size_t i = 0; i < sv.size(); i++) {
    sum += sv[i];
  }
  return sum;
}

// past the end, remove_prefix is out of bounds and substr throws
char default_view_remove_prefix_one_bad() {
  std::string_view sv;
  sv.remove_prefix(1);
  return *sv.data();
}

void null_deref_after_substr_past_end_ok() {
  std::string_view sv;
  sv.substr(1);
  int* p = nullptr;
  *p = 42;
}

// a callee that removes nothing keeps the data of the caller's view
void remove_nothing(std::string_view& sv) { sv.remove_prefix(0); }

std::string_view all_of(std::string_view sv) { return sv.substr(0); }

char default_view_data_deref_after_remove_nothing_bad() {
  std::string_view sv;
  remove_nothing(sv);
  return *sv.data();
}

char default_view_data_deref_after_all_of_bad() {
  std::string_view sv;
  return *all_of(sv).data();
}

char default_view_guarded_after_remove_nothing_ok() {
  std::string_view sv;
  remove_nothing(sv);
  const char* data = sv.data();
  return data ? *data : 'x';
}

int null_deref_after_guarded_remove_nothing_bad() {
  std::string_view sv;
  remove_nothing(sv);
  const char* data = sv.data();
  if (data && *data == 'x') {
    return 1;
  }
  int* p = nullptr;
  return *p;
}

int use_after_delete_after_remove_nothing_bad() {
  std::string_view sv;
  remove_nothing(sv);
  int* p = new int(42);
  delete p;
  return *p;
}

int use_after_delete_after_all_of_bad() {
  std::string_view sv;
  std::string_view all = all_of(sv);
  int* p = new int(42);
  delete p;
  return *p;
}

int empty_view_remove_nothing_keeps_data_ok(const char* s) {
  std::string_view sv(s, 0);
  remove_nothing(sv);
  if (sv.data() != s) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_view_all_of_keeps_data_ok(const char* s) {
  std::string_view sv(s, 0);
  if (all_of(sv).data() != s) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void remove_some(std::string_view& sv, size_t n) { sv.remove_prefix(n); }

// the summary of remove_some needs a buffer at the view's data, which the null
// of a default view cannot provide, so the rest of the path is lost
int FN_use_after_delete_after_remove_some_bad() {
  std::string_view sv;
  remove_some(sv, 0);
  int* p = new int(42);
  delete p;
  return *p;
}

// the source of memcpy must be valid even for a size of 0 (C17 7.24.1p2)
void memcpy_from_default_view_bad(char* dst) {
  std::string_view sv;
  memcpy(dst, sv.data(), sv.size());
}

void memcpy_from_literal_view_ok(char* dst) {
  std::string_view sv("abc");
  memcpy(dst, sv.data(), sv.size());
}

char literal_view_index_zero_ok() {
  std::string_view sv("abc");
  return sv[0];
}

char pointer_view_data_deref_ok(const char* p) {
  std::string_view sv(p, 3);
  return *sv.data();
}

char default_view_data_checked_ok() {
  std::string_view sv;
  if (sv.data() != nullptr) {
    return *sv.data();
  }
  return 'x';
}

const char* default_view_data_returned_ok() {
  std::string_view sv;
  return sv.data();
}

int default_view_size_loop_ok() {
  std::string_view sv;
  int sum = 0;
  for (size_t i = 0; i < sv.size(); i++) {
    sum += sv[i];
  }
  return sum;
}

int sum_chars(const char* p, size_t n) {
  int sum = 0;
  for (size_t i = 0; i < n; i++) {
    sum += p[i];
  }
  return sum;
}

int default_view_passed_with_size_ok() {
  std::string_view sv;
  return sum_chars(sv.data(), sv.size());
}

char default_view_empty_checked_ok() {
  std::string_view sv;
  return sv.empty() ? 'x' : *sv.data();
}

char default_view_reassigned_ok() {
  std::string_view sv;
  sv = "abc";
  return *sv.data();
}

} // namespace string_view
