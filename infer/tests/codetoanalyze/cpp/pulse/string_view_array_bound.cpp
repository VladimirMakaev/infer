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

namespace string_view_array_bound {

int* allocate_if_longer_than(const std::string& s, size_t n) {
  if (s.length() > n) {
    return new int(1);
  }
  return nullptr;
}

// a string read from a char[12] has at most 11 characters
void string_from_array_ref_short_ok(const char (&text)[12]) {
  std::string s(text);
  int* p = allocate_if_longer_than(s, 11);
}

// the count constructor reads exactly 12 characters, the terminating NUL
// included
void string_count_from_array_ref_bad(const char (&text)[12]) {
  std::string s(text, 12);
  int* p = allocate_if_longer_than(s, 11);
}

// a pointer cast to char (*)[4] and back is the caller's pointer: no array of
// four is read
int string_length_after_cast_back(const char (*alias)[4], int* p) {
  std::string s(reinterpret_cast<const char*>(alias));
  if (s.length() > 3) {
    return *p;
  }
  return 0;
}

int string_array_pointer_cast_back_bad() {
  const char* text = "abcdefgh";
  return string_length_after_cast_back(
      reinterpret_cast<const char (*)[4]>(text), nullptr);
}

#if __cplusplus >= 201703L

constexpr unsigned kInline = 14;

// Copies a short text into its own buffer and allocates for a longer one, which
// the holder owns.
struct SmallText {
  char buf[kInline];
  unsigned char inline_size;
  const char* heap;
  unsigned size;

  SmallText& operator=(const std::string_view& s) {
    size = s.size();
    if (size <= kInline) {
      inline_size = size;
      std::memcpy(buf, s.data(), size);
    } else {
      inline_size = 0xFE;
      heap = static_cast<const char*>(std::malloc(size));
      std::memcpy((void*)heap, s.data(), size);
    }
    return *this;
  }
};

// The template parameter is deduced as char[N] for a literal, which is
// converted in here.
template <typename T>
struct Field {
  T value;
  template <typename U>
  T operator=(const U& rhs) {
    return value = rhs;
  }
};

struct Record {
  Field<SmallText> text;
  int tag;
};

void wrapper_short_literal_delete_ok() {
  Record* r = new Record();
  r->text = "abcdefghijk";
  delete r;
}

void wrapper_long_literal_delete_bad() {
  Record* r = new Record();
  r->text = "abcdefghijklmnopqrstu";
  delete r;
}

void local_wrapper_short_literal_ok() {
  Field<SmallText> f;
  f = "abcdefghijk";
}

void local_wrapper_long_literal_bad() {
  Field<SmallText> f;
  f = "abcdefghijklmnopqrstu";
}

void set_from_array_ref(SmallText& t, const char (&text)[12]) { t = text; }

void array_ref_short_literal_ok() {
  SmallText t;
  set_from_array_ref(t, "abcdefghijk");
}

void set_from_long_array_ref(SmallText& t, const char (&text)[22]) { t = text; }

void array_ref_long_literal_bad() {
  SmallText t;
  set_from_long_array_ref(t, "abcdefghijklmnopqrstu");
}

void set_from_array_pointer(SmallText& t, const char (*text)[12]) { t = *text; }

void array_pointer_short_literal_ok() {
  SmallText t;
  set_from_array_pointer(t, &"abcdefghijk");
}

void local_array_short_text_ok() {
  char text[12] = "abcdefghijk";
  SmallText t;
  t = text;
}

void local_array_long_text_bad() {
  char text[22] = "abcdefghijklmnopqrstu";
  SmallText t;
  t = text;
}

void set_from_pointer(SmallText& t, const char* text) { t = text; }

// a pointer formal carries no array size, and the caller's literal is not
// consulted when the summary of set_from_pointer is applied
void FP_pointer_short_literal_ok() {
  SmallText t;
  set_from_pointer(t, "abcdefghijk");
}

// a pointer cast to char (*)[4] and back is the caller's pointer: no array of
// four is read
int view_size_after_cast_back(const char (*alias)[4], int* p) {
  const char* text = reinterpret_cast<const char*>(alias);
  std::string_view view(text);
  if (view.size() > 3) {
    return *p;
  }
  return 0;
}

int array_pointer_cast_back_bad() {
  const char* text = "abcdefgh";
  return view_size_after_cast_back(reinterpret_cast<const char (*)[4]>(text),
                                   nullptr);
}

int view_size_of_reference_address(const char (&alias)[4], int* p) {
  std::string_view view(reinterpret_cast<const char*>(&alias));
  if (view.size() > 3) {
    return *p;
  }
  return 0;
}

int array_reference_cast_back_bad() {
  const char* text = "abcdefgh";
  return view_size_of_reference_address(
      reinterpret_cast<const char (&)[4]>(*text), nullptr);
}

// the bound is in the summary: a caller comparing the size with a value that
// the array cannot hold does not take that branch
bool view_has_size(const char (&text)[4], size_t n) {
  std::string_view view(text);
  if (view.size() == n) {
    return true;
  }
  return false;
}

void view_size_within_array_bad() {
  int* p = nullptr;
  if (view_has_size("abc", 3)) {
    *p = 1;
  }
}

void view_size_beyond_array_ok() {
  int* p = nullptr;
  if (view_has_size("abc", 8)) {
    *p = 1;
  }
}

int view_size_of_array_reference(const char (&text)[4], int* p) {
  std::string_view view(text);
  if (view.size() > 3) {
    return *p;
  }
  return 0;
}

int view_size_of_array_pointer(const char (*text)[4], int* p) {
  std::string_view view(*text);
  if (view.size() > 3) {
    return *p;
  }
  return 0;
}

// The bound trusts the array type that the callee reads. A caller can retype a
// longer array as char[4]; the callee then reads the whole array, and the null
// dereference is missed.
int FN_array_reference_retyped_longer_array_bad() {
  return view_size_of_array_reference(
      reinterpret_cast<const char (&)[4]>("abcdefgh"), nullptr);
}

int FN_array_pointer_retyped_longer_array_bad() {
  return view_size_of_array_pointer(
      reinterpret_cast<const char (*)[4]>(&"abcdefgh"), nullptr);
}

#endif

} // namespace string_view_array_bound
