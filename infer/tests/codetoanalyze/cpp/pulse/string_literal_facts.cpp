/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <string>
#include <utility>
#include <vector>

// A string built from a whole string literal holds exactly that literal, also when a constructor
// that forwards its argument builds it.
namespace string_literal_facts {

struct Named {
  std::string name;
  int value;
  Named(const char* name, int value) : name(name), value(value) {}
};

int* find_named(std::vector<Named>& entries, const std::string& key) {
  auto it = std::find_if(entries.begin(), entries.end(), [&key](const Named& entry) {
    return entry.name == key;
  });
  return it == entries.end() ? nullptr : &it->value;
}

void forwarded_name_equals_literal_ok() {
  Named named("alpha", 1);
  if (named.name != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

void pair_key_equals_literal_ok() {
  std::pair<std::string, int> entry{"alpha", 1};
  std::string key = "alpha";
  if (entry.first != key) {
    int* p = nullptr;
    *p = 1;
  }
}

void present_name_ok() {
  std::vector<Named> entries;
  entries.push_back(Named("alpha", 1));
  *find_named(entries, "alpha") = 2;
}

void present_second_name_ok() {
  std::vector<Named> entries;
  entries.push_back(Named("alpha", 1));
  entries.push_back(Named("beta", 2));
  *find_named(entries, "beta") = 3;
}

void absent_name_bad() {
  std::vector<Named> entries;
  entries.push_back(Named("alpha", 1));
  *find_named(entries, "beta") = 2;
}

void empty_entries_bad() {
  std::vector<Named> entries;
  *find_named(entries, "alpha") = 2;
}

void guarded_lookup_ok() {
  std::vector<Named> entries;
  entries.push_back(Named("alpha", 1));
  int* value = find_named(entries, "beta");
  if (value != nullptr) {
    *value = 2;
  }
}

void raw_null_bad() {
  int* p = nullptr;
  *p = 1;
}

void pair_key_differs_bad() {
  std::pair<std::string, int> entry{"alpha", 1};
  std::string key = "omega";
  if (entry.first != key) {
    int* p = nullptr;
    *p = 1;
  }
}

void pair_key_changed_bad() {
  std::pair<std::string, int> entry{"alpha", 1};
  entry.first[0] = 'A';
  if (entry.first != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

void change_first(std::string& text) { text[0] = 'A'; }

void pair_key_changed_by_callee_bad() {
  std::pair<std::string, int> entry{"alpha", 1};
  change_first(entry.first);
  if (entry.first != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

void literal_through_variable_ok() {
  const char* text = "alpha";
  std::string copy(text);
  if (copy != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

void parameter_compared_bad(const char* text) {
  std::string copy(text);
  if (copy != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

void forwarded_parameter_compared_bad(const char* text) {
  std::pair<std::string, int> entry{text, 1};
  if (entry.first != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Prefix {
  std::string text;
  explicit Prefix(const char* text) : text(text, 3) {}
};

void forwarded_prefix_differs_bad() {
  Prefix prefix("alpha");
  if (prefix.text != std::string("alpha")) {
    int* p = nullptr;
    *p = 1;
  }
}

// A string built from a C string holds its characters before the first NUL.
struct Forward {
  std::string text;
  explicit Forward(const char* input) : text(input) {}
};

void direct_interior_nul_size_bad() {
  std::string text("a\0b");
  if (text.size() == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void direct_interior_nul_size_ok() {
  std::string text("a\0b");
  if (text.size() == 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void direct_leading_nul_empty_bad() {
  std::string text("\0b");
  if (text.empty()) {
    int* p = nullptr;
    *p = 1;
  }
}

void direct_leading_nul_not_empty_ok() {
  std::string text("\0b");
  if (!text.empty()) {
    int* p = nullptr;
    *p = 1;
  }
}

void forwarded_interior_nul_size_bad() {
  Forward forward("a\0b");
  if (forward.text.size() == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void forwarded_leading_nul_length_bad() {
  Forward forward("\0b");
  if (forward.text.length() == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// Equal strings have equal lengths.
void equal_then_length_differs_ok() {
  Forward forward("abc");
  std::string same("abc");
  if (forward.text == same && forward.text.length() != same.length()) {
    int* p = nullptr;
    *p = 1;
  }
}

void equal_then_size_differs_ok() {
  Forward forward("abc");
  std::string same("abc");
  if (forward.text == same && forward.text.size() != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void equal_and_length_matches_bad() {
  Forward forward("abc");
  std::string same("abc");
  if (forward.text == same && forward.text.length() == 3) {
    int* p = nullptr;
    *p = 1;
  }
}

// The constructors branch on the length before their caller supplies the literal. Every branch
// still reaches what follows the call, so the reports there stay manifest.
struct Branched {
  std::string text;
  int tag;
  Branched(const char* input, bool flag) : text(input), tag(0) {
    if (text.length() == 3) {
      tag = flag ? 1 : 2;
    }
  }
};

void length_branch_then_null_bad(bool flag) {
  Branched branched("abc", flag);
  int* p = nullptr;
  *p = 1;
}

void length_branch_equal_tag_ok(bool flag) {
  Branched branched("abc", flag);
  if (branched.text == std::string("abc") && !branched.tag) {
    int* p = nullptr;
    *p = 1;
  }
}

// The branch where the length is not 3 is kept, and there the comparison follows the base model,
// which finds the strings different.
void FP_length_branch_equals_literal_ok(bool flag) {
  Branched branched("abc", flag);
  if (branched.text != std::string("abc")) {
    int* p = nullptr;
    *p = 1;
  }
}

void length_branch_compare_then_null_bad(bool flag) {
  Branched branched("abcd", flag);
  if (branched.text == std::string("abcd")) {
    int* p = nullptr;
    *p = 1;
  }
}

// More branches than the disjunct limit keeps for the constructor's summary.
struct Flags {
  std::string text;
  int tag;
  Flags(const char* input, bool a, bool b, bool c, bool d, bool e) : text(input), tag(0) {
    if (text.length() == 3) {
      if (a) {
        tag += 1;
      }
      if (b) {
        tag += 2;
      }
      if (c) {
        tag += 4;
      }
      if (d) {
        tag += 8;
      }
      if (e) {
        tag += 16;
      }
    } else {
      tag = 32;
    }
  }
};

void many_branches_matching_literal_bad(bool a, bool b, bool c, bool d, bool e) {
  Flags flags("abc", a, b, c, d, e);
  int* p = nullptr;
  *p = 1;
}

void many_branches_other_literal_bad(bool a, bool b, bool c, bool d, bool e) {
  Flags flags("abcd", a, b, c, d, e);
  int* p = nullptr;
  *p = 1;
}

using Table = std::vector<std::pair<std::string, int>>;

int* find_in_loop(Table& table, const std::string& key) {
  for (auto& entry : table) {
    if (entry.first == key) {
      return &entry.second;
    }
  }
  return nullptr;
}

int* find_pair(Table& table, const std::string& key) {
  auto it =
      std::find_if(table.begin(), table.end(), [&key](const std::pair<std::string, int>& entry) {
        return entry.first == key;
      });
  return it == table.end() ? nullptr : &it->second;
}

// Lookups among std::pair elements, and in a vector built from an initializer list, still lose
// the key, also when the caller builds the key string itself.
void FP_initializer_list_loop_ok() {
  Table table{{"alpha", 1}};
  *find_in_loop(table, "alpha") = 2;
}

void FP_initializer_list_find_if_ok() {
  Table table{{"alpha", 1}};
  *find_pair(table, "alpha") = 2;
}

void FP_pushed_pair_find_if_ok() {
  Table table;
  table.push_back({"alpha", 1});
  *find_pair(table, "alpha") = 2;
}

void absent_pair_key_bad() {
  Table table{{"alpha", 1}};
  *find_in_loop(table, "beta") = 2;
}
}  // namespace string_literal_facts
