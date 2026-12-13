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

namespace pair_lookup {

using Entry = std::pair<std::string, int>;

int* find_value(std::vector<Entry>& entries, const std::string& key) {
  auto it = std::find_if(entries.begin(), entries.end(), [&key](const Entry& entry) {
    return entry.first == key;
  });
  return it == entries.end() ? nullptr : &it->second;
}

void pushed_present_key_ok() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  *find_value(entries, "alpha") = 2;
}

void copy_pushed_present_key_ok() {
  std::vector<Entry> entries;
  Entry entry(std::string("alpha"), 1);
  entries.push_back(entry);
  *find_value(entries, "alpha") = 2;
}

void pushed_absent_key_bad() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  *find_value(entries, "beta") = 2;
}

void pushed_same_length_key_bad() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  *find_value(entries, "alpho") = 2;
}

void empty_vector_lookup_bad() {
  std::vector<Entry> entries;
  *find_value(entries, "alpha") = 2;
}

void changed_key_lookup_bad() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  entries[0].first = "gamma";
  *find_value(entries, "alpha") = 2;
}

// the key of a moved-from pair is not known any more (libc++ leaves it empty)
void moved_from_source_lookup_bad() {
  std::vector<Entry> moved_to;
  std::vector<Entry> entries;
  Entry entry(std::string("alpha"), 1);
  moved_to.push_back(std::move(entry));
  entries.push_back(entry);
  *find_value(entries, "alpha") = 2;
}

// the pushed element holds the pushed members
void pushed_second_ok() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  if (entries.back().second != 1) {
    int* p = nullptr;
    *p = 0;
  }
}

void pushed_second_bad() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  if (entries.back().second == 1) {
    int* p = nullptr;
    *p = 0;
  }
}

// pushing a pair leaves what is known about other strings alone
void string_kept_across_push_ok() {
  std::string key("alpha");
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("beta"), 1));
  if (!(key == std::string("alpha"))) {
    int* p = nullptr;
    *p = 0;
  }
}

void string_kept_across_push_bad() {
  std::string key("alpha");
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("beta"), 1));
  if (key == std::string("alpha")) {
    int* p = nullptr;
    *p = 0;
  }
}

// a member with copy and move constructors of its own is not copied member by member: here they
// change the key, so the lookup really fails
struct Renamed {
  explicit Renamed(std::string n) : name(std::move(n)) {}
  Renamed(const Renamed& other) : name(other.name + "-copy") {}
  Renamed(Renamed&& other) : name(other.name + "-moved") {}
  std::string name;
};

using RenamedEntry = std::pair<Renamed, int>;

int* find_renamed(std::vector<RenamedEntry>& entries, const std::string& key) {
  auto it = std::find_if(entries.begin(), entries.end(), [&key](const RenamedEntry& entry) {
    return entry.first.name == key;
  });
  return it == entries.end() ? nullptr : &it->second;
}

void renamed_key_lookup_bad() {
  std::vector<RenamedEntry> entries;
  entries.push_back(RenamedEntry(Renamed(std::string("alpha")), 1));
  *find_renamed(entries, "alpha") = 2;
}

// FP: emplace_back builds the pair member by member too, but its model is still taken to hide
// effects on strings, which drops the facts about the key
void FP_emplaced_present_key_ok() {
  std::vector<Entry> entries;
  entries.emplace_back(Entry(std::string("alpha"), 1));
  *find_value(entries, "alpha") = 2;
}

// FP: the second push may reallocate, and the elements of the new array are not known
void FP_two_pushes_present_key_ok() {
  std::vector<Entry> entries;
  entries.push_back(Entry(std::string("alpha"), 1));
  entries.push_back(Entry(std::string("beta"), 2));
  *find_value(entries, "alpha") = 2;
}

// FP: std::make_pair's model copies a class-typed value through its first word, so the key of
// the pair it builds is not known
void FP_make_pair_present_key_ok() {
  std::vector<Entry> entries;
  entries.push_back(std::make_pair(std::string("alpha"), 1));
  *find_value(entries, "alpha") = 2;
}

// FP: only std::pair is known to copy member by member; a class of one's own with defaulted copy
// and move constructors is not, as the frontend does not tell "= default" from a written body
struct Defaulted {
  Defaulted(std::string f, int s) : first(std::move(f)), second(s) {}
  Defaulted(const Defaulted&) = default;
  Defaulted(Defaulted&&) = default;
  std::string first;
  int second;
};

int* find_defaulted(std::vector<Defaulted>& entries, const std::string& key) {
  auto it = std::find_if(entries.begin(), entries.end(), [&key](const Defaulted& entry) {
    return entry.first == key;
  });
  return it == entries.end() ? nullptr : &it->second;
}

void FP_defaulted_present_key_ok() {
  std::vector<Defaulted> entries;
  entries.push_back(Defaulted(std::string("alpha"), 1));
  *find_defaulted(entries, "alpha") = 2;
}

} // namespace pair_lookup
