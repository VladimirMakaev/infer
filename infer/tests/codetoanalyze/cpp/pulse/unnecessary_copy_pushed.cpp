/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstring>
#include <cwchar>
#include <ios>
#include <string>
#include <utility>
#include <vector>

extern std::string __infer_taint_source();
extern void __infer_taint_sink(const std::vector<std::string>&);

namespace unnecessary_copy_pushed {
struct Glyph {
  unsigned char value;
};

int glyph_copies = 0;
} // namespace unnecessary_copy_pushed

// a program-defined character type whose traits observe every copy of a string
namespace std {
template <>
struct char_traits<unnecessary_copy_pushed::Glyph> {
  typedef unnecessary_copy_pushed::Glyph char_type;
  typedef unsigned int int_type;
  typedef streamoff off_type;
  typedef streampos pos_type;
  typedef mbstate_t state_type;

  static void assign(char_type& out, const char_type& in) noexcept { out = in; }
  static bool eq(char_type a, char_type b) noexcept { return a.value == b.value; }
  static bool lt(char_type a, char_type b) noexcept { return a.value < b.value; }
  static int compare(const char_type* a, const char_type* b, size_t n) noexcept {
    for (; n; --n, ++a, ++b) {
      if (!eq(*a, *b)) {
        return lt(*a, *b) ? -1 : 1;
      }
    }
    return 0;
  }
  static size_t length(const char_type* s) noexcept {
    size_t n = 0;
    while (s[n].value) {
      ++n;
    }
    return n;
  }
  static const char_type* find(const char_type* s, size_t n, const char_type& x) noexcept {
    for (; n; --n, ++s) {
      if (eq(*s, x)) {
        return s;
      }
    }
    return nullptr;
  }
  static char_type* move(char_type* dst, const char_type* src, size_t n) noexcept {
    return static_cast<char_type*>(memmove(dst, src, n * sizeof(char_type)));
  }
  static char_type* copy(char_type* dst, const char_type* src, size_t n) noexcept {
    ++unnecessary_copy_pushed::glyph_copies;
    return static_cast<char_type*>(memcpy(dst, src, n * sizeof(char_type)));
  }
  static char_type* assign(char_type* dst, size_t n, char_type x) noexcept {
    for (size_t i = 0; i < n; ++i) {
      dst[i] = x;
    }
    return dst;
  }
  static int_type to_int_type(char_type x) noexcept { return x.value; }
  static char_type to_char_type(int_type x) noexcept {
    char_type c = {static_cast<unsigned char>(x)};
    return c;
  }
  static bool eq_int_type(int_type a, int_type b) noexcept { return a == b; }
  static int_type eof() noexcept { return 256; }
  static int_type not_eof(int_type i) noexcept { return i == eof() ? 0 : i; }
};
} // namespace std

namespace unnecessary_copy_pushed {

// no body: may write every element of the vector
void use_all(std::vector<std::string>& v);

std::string make_string();

struct Item {
  std::string name;
};

// The vector stores a copy of its own, and a member of another object is no element of a vector:
// nothing done to the vector reaches `name` or `item.name`, so a const reference would do.
size_t pushed_then_vector_to_unknown_bad(const Item& item, std::vector<std::string>& out) {
  std::string name = item.name;
  out.push_back(name);
  use_all(out);
  return name.size();
}

size_t inserted_then_vector_to_unknown_bad(const Item& item, std::vector<std::string>& out) {
  std::string name = item.name;
  out.insert(out.end(), name);
  use_all(out);
  return name.size();
}

size_t inserted_once_then_vector_to_unknown_bad(const Item& item,
                                                std::vector<std::string>& out) {
  std::string name = item.name;
  out.insert(out.end(), 1, name);
  use_all(out);
  return name.size();
}

size_t emplaced_then_vector_to_unknown_bad(const Item& item, std::vector<std::string>& out) {
  std::string name = item.name;
  out.emplace(out.begin(), name);
  use_all(out);
  return name.size();
}

// a local is no element of a vector either
size_t local_source_pushed_then_vector_to_unknown_bad(std::vector<std::string>& out) {
  std::string local = make_string();
  std::string name = local;
  out.push_back(name);
  use_all(out);
  return name.size() + local.size();
}

// The recursive call has no summary yet, so it is an unknown call on the vector.
void pushed_then_recursive_call_bad(const Item& item, std::vector<std::string>& out, int n) {
  std::string name = item.name;
  if (n > 0) {
    out.push_back(name);
    pushed_then_recursive_call_bad(item, out, n - 1);
  }
}

size_t pushed_only_bad(const Item& item, std::vector<std::string>& out) {
  std::string name = item.name;
  out.push_back(name);
  return name.size();
}

// the copy itself is changed after it is pushed: it is needed
size_t pushed_then_modified_ok(const Item& item, std::vector<std::string>& out) {
  std::string name = item.name;
  out.push_back(name);
  use_all(out);
  name.append("x");
  return name.size();
}

// The referenced string may be an element of the vector, as in f(out.front(), out), which the
// callee may change: the copy is needed.
size_t reference_source_pushed_then_vector_to_unknown_ok(const std::string& src,
                                                         std::vector<std::string>& out) {
  std::string name = src;
  out.push_back(name);
  use_all(out);
  return name.size();
}

// The copy is of an element of `first`, which the callee may change when `second` is `first`.
size_t copy_of_element_pushed_then_vector_to_unknown_ok(const Item& item,
                                                        std::vector<std::string>& first,
                                                        std::vector<std::string>& second) {
  first.push_back(item.name);
  std::string name = first.back();
  second.push_back(name);
  use_all(second);
  return name.size();
}

// the copy is moved into the vector, then read beside its intact source
size_t moved_then_read_ok(std::string src, std::vector<std::string>& out) {
  std::string name = src;
  out.push_back(std::move(name));
  use_all(out);
  return name.size() + src.size();
}

// The source is an element of the vector, which the callee may clear: a reference would dangle.
size_t own_element_pushed_then_vector_to_unknown_ok(std::vector<std::string>& out) {
  std::string first = out.front();
  out.push_back(first);
  use_all(out);
  return first.size();
}

// The push may reallocate the elements and free the source, which is not taken into account.
size_t FP_own_element_pushed_ok(std::vector<std::string>& out) {
  std::string first = out.front();
  out.push_back(first);
  return first.size();
}

// a user allocator observes the copies of a string through its copy hook
int allocator_copies = 0;

template <class T>
struct CountingAllocator : std::allocator<T> {
  template <class U>
  struct rebind {
    typedef CountingAllocator<U> other;
  };
  CountingAllocator select_on_container_copy_construction() const {
    ++allocator_copies;
    return *this;
  }
};

typedef std::basic_string<char, std::char_traits<char>, CountingAllocator<char> > CountedString;

struct CountedItem {
  CountedString name;
};

void use_counted(std::vector<CountedString>& v);

int user_string_allocator_ok(const CountedItem& item, std::vector<CountedString>& out) {
  allocator_copies = 0;
  CountedString name = item.name;
  out.push_back(name);
  use_counted(out);
  return allocator_copies + name.size();
}

typedef std::basic_string<Glyph> GlyphString;

struct GlyphItem {
  GlyphString name;
};

void use_glyphs(std::vector<GlyphString>& v);

// the traits of a program-defined character type observe the copies
int user_char_traits_ok(const GlyphItem& item, std::vector<GlyphString>& out) {
  glyph_copies = 0;
  GlyphString name = item.name;
  out.push_back(name);
  use_glyphs(out);
  return glyph_copies + static_cast<int>(name.size());
}

typedef std::vector<std::string, CountingAllocator<std::string> > CountedVector;

void use_counted_vector(CountedVector& v);

size_t user_vector_allocator_ok(const Item& item, CountedVector& out) {
  std::string name = item.name;
  out.push_back(name);
  use_counted_vector(out);
  return name.size();
}

// A vector holding a tainted string is tainted, however the string got there. Each source changes
// after the push, so the copies are needed and only the flow to the sink is checked.
void pushed_copy_to_sink_bad() {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  std::vector<std::string> out;
  out.push_back(name);
  item.name.clear();
  __infer_taint_sink(out);
}

void inserted_copy_to_sink_bad() {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  std::vector<std::string> out;
  out.insert(out.end(), name);
  item.name.clear();
  __infer_taint_sink(out);
}

void inserted_once_copy_to_sink_bad() {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  std::vector<std::string> out;
  out.insert(out.end(), 1, name);
  item.name.clear();
  __infer_taint_sink(out);
}

void emplaced_copy_to_sink_bad() {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  std::vector<std::string> out;
  out.emplace(out.begin(), name);
  item.name.clear();
  __infer_taint_sink(out);
}

void local_copy_to_sink_bad() {
  std::string local = __infer_taint_source();
  std::string name = local;
  std::vector<std::string> out;
  out.push_back(name);
  local.clear();
  __infer_taint_sink(out);
}

void moved_copy_to_sink_bad() {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  std::vector<std::string> out;
  out.push_back(std::move(name));
  item.name.clear();
  __infer_taint_sink(out);
}

// the taint of an element of its own survives the summary of the procedure that pushed it
void push_tainted_copy(std::vector<std::string>& out) {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  out.push_back(name);
  item.name.clear();
}

void pushed_copy_through_output_parameter_to_sink_bad() {
  std::vector<std::string> out;
  push_tainted_copy(out);
  __infer_taint_sink(out);
}

std::vector<std::string> vector_of_tainted_copy() {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  std::vector<std::string> out;
  out.push_back(name);
  item.name.clear();
  return out;
}

void pushed_copy_in_returned_vector_to_sink_bad() {
  std::vector<std::string> out = vector_of_tainted_copy();
  __infer_taint_sink(out);
}

// the element of its own still carries the taint, and the copy is reported
size_t pushed_copy_to_sink_then_vector_to_unknown_bad(std::vector<std::string>& out) {
  Item item;
  item.name = __infer_taint_source();
  std::string name = item.name;
  out.push_back(name);
  __infer_taint_sink(out);
  use_all(out);
  return name.size();
}

void pushed_clean_copy_to_sink_ok() {
  Item item;
  item.name = "clean";
  std::string name = item.name;
  std::vector<std::string> out;
  out.push_back(name);
  item.name.clear();
  __infer_taint_sink(out);
}

} // namespace unnecessary_copy_pushed
