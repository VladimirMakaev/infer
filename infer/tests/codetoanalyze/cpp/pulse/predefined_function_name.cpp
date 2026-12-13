/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

// __func__, __FUNCTION__ and __PRETTY_FUNCTION__ name the enclosing function:
// their text is never empty, so the paths for an empty name cannot be the only
// ones

namespace predefined_function_name {

int long_name_length(const char* name, int* p) {
  std::string s(name);
  return s.length() > 3 ? *p : 0;
}

int func_string_length_bad() { return long_name_length(__func__, nullptr); }

void require_nonempty_string(const char* name) {
  std::string s(name);
  if (s.empty()) {
    std::abort();
  }
}

int after_require_string_of_func_bad() {
  require_nonempty_string(__func__);
  int* p = nullptr;
  return *p;
}

int string_of_func_checked_in_place_bad() {
  std::string s(__func__);
  if (s.empty()) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// a literal that is not empty, as a control
int after_require_string_of_literal_bad() {
  require_nonempty_string("name");
  int* p = nullptr;
  return *p;
}

// The initializer of a static member of a class template is translated for the
// template itself, where the enclosing function is dependent and clang
// computes no name: the name is then an array of the function whose address is
// not null and whose text is unknown. No instance is used, so only the lambdas
// of the template are analyzed. Here the null check reports nothing.
template <class T>
struct DependentName {
  static int checked;
  static int viewed;
};

template <class T>
int DependentName<T>::checked = [] {
  const char* name = __func__;
  if (name == nullptr) {
    int* p = nullptr;
    *p = 1;
  }
  return 1;
}();

} // namespace predefined_function_name

#if __cplusplus >= 201703L

#include <algorithm>
#include <string_view>
#include <vector>

namespace predefined_function_name {

// the view is built in the procedure that names itself
int func_view_in_place_bad() {
  std::string_view view(__func__);
  int* p = nullptr;
  return view.empty() ? 0 : *p;
}

void require_nonempty_view(std::string_view view) {
  if (view.empty()) {
    std::abort();
  }
}

int after_require_view_of_func_bad() {
  require_nonempty_view(__func__);
  int* p = nullptr;
  return *p;
}

int nonempty_name_view(const char* name, int* p) {
  std::string_view view(name);
  return view.empty() ? 0 : *p;
}

int long_name_view(const char* name, int* p) {
  std::string_view view(name);
  return view.size() > 3 ? *p : 0;
}

int func_view_nonempty_bad() { return nonempty_name_view(__func__, nullptr); }

int function_macro_view_long_bad() {
  return long_name_view(__FUNCTION__, nullptr);
}

int pretty_function_view_nonempty_bad() {
  return nonempty_name_view(__PRETTY_FUNCTION__, nullptr);
}

void require_nonempty_name(const char* name) {
  std::string_view view(name);
  if (view.empty()) {
    std::abort();
  }
}

int after_require_name_of_func_bad() {
  require_nonempty_name(__func__);
  int* p = nullptr;
  return *p;
}

int after_require_name_of_literal_bad() {
  require_nonempty_name("name");
  int* p = nullptr;
  return *p;
}

struct ScopedTrace {
  std::string_view name;
  explicit ScopedTrace(const char* n) : name(n) {}
};

int scoped_trace_of_func_bad() {
  ScopedTrace trace(__func__);
  int* p = nullptr;
  return trace.name.empty() ? 0 : *p;
}

// two uses of the name denote the same text
void two_uses_same_pointer_ok() {
  if (__func__ != __func__) {
    int* p = nullptr;
    *p = 1;
  }
}

void two_uses_same_string_ok() {
  std::string a(__func__);
  std::string b(__func__);
  if (a != b) {
    int* p = nullptr;
    *p = 1;
  }
}

// a use of the name has no effect on what is known about other strings
struct Entry {
  std::string key;
  int value = 0;
  explicit Entry(std::string k) : key(std::move(k)) {}
};

Entry* find_entry(std::vector<Entry>& entries, const std::string& key) {
  auto it = std::find_if(entries.begin(), entries.end(),
                         [&key](auto& entry) { return entry.key == key; });
  return it == entries.end() ? nullptr : &*it;
}

void registered_key_found_ok() {
  std::vector<Entry> entries;
  entries.push_back(Entry("first"));
  find_entry(entries, "first")->value = 1;
}

void registered_key_found_after_name_in_local_ok() {
  const char* name = __func__;
  std::vector<Entry> entries;
  entries.push_back(Entry("first"));
  find_entry(entries, "first")->value = 1;
}

void trace_name(const char* name) { (void)name; }

void registered_key_found_after_traced_name_ok() {
  trace_name(__func__);
  std::vector<Entry> entries;
  entries.push_back(Entry("first"));
  find_entry(entries, "first")->value = 1;
}

void registered_by_name_found_ok() {
  std::vector<Entry> entries;
  entries.push_back(Entry(__func__));
  find_entry(entries, __func__)->value = 1;
}

void registered_key_found_after_name_string_ok() {
  std::string tag(__func__);
  std::vector<Entry> entries;
  entries.push_back(Entry("first"));
  find_entry(entries, "first")->value = 1;
}

// In the template's own lambda the construction of the view is dependent and
// translated as an unknown call, so the null dereference after the emptiness
// test is reported, as it is for any instance, whose name is not empty.
template <class T>
int DependentName<T>::viewed = [] {
  std::string_view view(__func__);
  if (view.empty()) {
    return 0;
  }
  int* p = nullptr;
  *p = 1;
  return 1;
}();

} // namespace predefined_function_name

#endif
