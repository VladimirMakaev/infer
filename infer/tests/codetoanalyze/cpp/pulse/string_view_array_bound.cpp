/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <string>
#include <string_view>

namespace string_view_array_bound {

// The length of a string read from a pointer that the caller set to a literal
// is the length of that literal.
int string_length_check(const char* text, int* p) {
  std::string s(text);
  if (s.length() > 3) {
    return *p;
  }
  return 0;
}

int string_short_literal_ok() { return string_length_check("abc", nullptr); }

int string_long_literal_bad() {
  return string_length_check("abcdefgh", nullptr);
}

int string_literal_variable_bad() {
  const char* text = "abcdefgh";
  return string_length_check(text, nullptr);
}

// a text that is not a literal has an unknown length
int string_unknown_text_bad(const char* text) {
  return string_length_check(text, nullptr);
}

int string_literal_offset_bad() {
  const char* text = "abcdefgh";
  return string_length_check(text + 1, nullptr);
}

// the count constructor reads three characters, the terminating NUL included
int string_count_check(const char* text, int* p) {
  std::string s(text, 3);
  if (s.length() > 2) {
    return *p;
  }
  return 0;
}

int string_count_includes_nul_bad() {
  return string_count_check("ab", nullptr);
}

// the buffer changes between the two reads
int two_reads_check(char* buffer, int* p) {
  std::string first(buffer);
  std::strcpy(buffer, "abcdefgh");
  std::string second(buffer);
  if (first.length() != second.length()) {
    return *p;
  }
  return 0;
}

int buffer_changed_between_reads_bad() {
  char buffer[16] = "abc";
  return two_reads_check(buffer, nullptr);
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

using Short = const char[4];
using Long = const char[9];

// a pointer to char[4] retyped back as the char[9] that it points to
int string_after_retyping_back(Short* p, int* q) {
  std::string s(*reinterpret_cast<Long*>(p));
  return s.length() > 3 ? *q : 0;
}

int string_pointer_retyped_back_bad() {
  return string_after_retyping_back(reinterpret_cast<Short*>(&"abcdefgh"),
                                    nullptr);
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

void set_through_array_ref(SmallText& t, const char (&text)[12]) {
  set_from_array_ref(t, text);
}

void two_calls_short_literal_ok() {
  SmallText t;
  set_through_array_ref(t, "abcdefghijk");
}

// the declared size of the array is not used: a caller that passes no literal
// leaves the length unknown
void FP_array_ref_unknown_text_ok(const char (&text)[12]) {
  SmallText t;
  set_from_array_ref(t, text);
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

void set_from_pointer(SmallText& t, const char* text) { t = text; }

void pointer_short_literal_ok() {
  SmallText t;
  set_from_pointer(t, "abcdefghijk");
}

void pointer_long_literal_bad() {
  SmallText t;
  set_from_pointer(t, "abcdefghijklmnopqrstu");
}

// the contents of an array are not a literal
void FP_local_array_short_text_ok() {
  char text[12] = "abcdefghijk";
  SmallText t;
  t = text;
}

void local_array_long_text_bad() {
  char text[22] = "abcdefghijklmnopqrstu";
  SmallText t;
  t = text;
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

int view_after_retyping_back(Short* p, int* q) {
  std::string_view view(*reinterpret_cast<Long*>(p));
  return view.size() > 3 ? *q : 0;
}

int view_pointer_retyped_back_bad() {
  return view_after_retyping_back(reinterpret_cast<Short*>(&"abcdefgh"),
                                  nullptr);
}

int view_after_retyping_reference_back(Short& a, int* q) {
  std::string_view view(reinterpret_cast<Long&>(a));
  return view.size() > 3 ? *q : 0;
}

int view_reference_retyped_back_bad() {
  return view_after_retyping_reference_back(
      reinterpret_cast<Short&>("abcdefgh"), nullptr);
}

int view_after_integer_round_trip(Short* p, int* q) {
  std::string_view view(
      reinterpret_cast<const char*>(reinterpret_cast<std::uintptr_t>(p)));
  return view.size() > 3 ? *q : 0;
}

int view_integer_round_trip_bad() {
  const char* text = "abcdefgh";
  return view_after_integer_round_trip(reinterpret_cast<Short*>(text), nullptr);
}

// the length is in the summary: a caller comparing the size with a value other
// than the length of its literal does not take that branch
bool view_has_size(const char (&text)[4], size_t n) {
  std::string_view view(text);
  if (view.size() == n) {
    return true;
  }
  return false;
}

void view_size_equal_literal_length_bad() {
  int* p = nullptr;
  if (view_has_size("abc", 3)) {
    *p = 1;
  }
}

void view_size_other_than_literal_length_ok() {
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

// a caller can retype a longer literal as char[4]: the callee reads the whole
// literal
int array_reference_retyped_longer_array_bad() {
  return view_size_of_array_reference(
      reinterpret_cast<const char (&)[4]>("abcdefgh"), nullptr);
}

int array_pointer_retyped_longer_array_bad() {
  return view_size_of_array_pointer(
      reinterpret_cast<const char (*)[4]>(&"abcdefgh"), nullptr);
}

#endif

} // namespace string_view_array_bound
