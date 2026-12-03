/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <string>

// A copy is needed when its source can change after it. Once a pointer to the source is stored
// where other code can reach it, that code may write through it without the analysis seeing the
// write, so the copy must not be reported as unnecessary.
namespace copy_source_escapes {

std::string* reachable_string = nullptr;

void change_reachable_string() {
  if (reachable_string) {
    (*reachable_string)[0] = 'X';
  }
}

template <class T>
struct ChangingAllocator : std::allocator<T> {
  using value_type = T;
  template <class U>
  struct rebind {
    using other = ChangingAllocator<U>;
  };
  ChangingAllocator() = default;
  template <class U>
  ChangingAllocator(const ChangingAllocator<U>&) {}
  T* allocate(std::size_t n) {
    change_reachable_string();
    return std::allocator<T>{}.allocate(n);
  }
};

using ChangingString =
    std::basic_string<char, std::char_traits<char>, ChangingAllocator<char>>;

// the allocator of [other] changes [s] through the global
bool changed_by_allocator_ok() {
  std::string s("a string long enough to require an allocation of its own buffer");
  std::string saved(s);
  reachable_string = &s;
  ChangingString other("a string long enough to require an allocation of its own buffer");
  reachable_string = nullptr;
  return s == saved;
}

void unknown_function();

bool escaped_then_unknown_call_ok() {
  std::string s("a string long enough to require an allocation of its own buffer");
  std::string saved(s);
  reachable_string = &s;
  unknown_function();
  reachable_string = nullptr;
  return s == saved;
}

bool escaped_into_out_parameter_ok(std::string** out) {
  std::string s("a string long enough to require an allocation of its own buffer");
  std::string saved(s);
  *out = &s;
  unknown_function();
  *out = nullptr;
  return s == saved;
}

bool unmodified_copy_bad() {
  std::string s("a string long enough to require an allocation of its own buffer");
  std::string saved(s);
  unknown_function();
  return s == saved;
}

// an alias held in a local does not escape, and nothing writes through it
bool local_alias_unmodified_copy_bad() {
  std::string s("a string long enough to require an allocation of its own buffer");
  std::string saved(s);
  std::string* alias = &s;
  unknown_function();
  return *alias == saved;
}

// storing null where other code can reach it hands out no pointer to the source
bool null_stored_to_escaping_locations_bad(std::string** out) {
  std::string s("a string long enough to require an allocation of its own buffer");
  std::string saved(s);
  reachable_string = nullptr;
  *out = nullptr;
  unknown_function();
  return s == saved;
}

}  // namespace copy_source_escapes
