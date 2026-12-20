/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <vector>
#if __cplusplus >= 201703L
#include <optional>
#endif

// Copies into a local variable whose suggested remedy is to move from the
// source: an arm of a `?:` whose arms differ in type or value category (a
// reference bound to its result still copies), a copy assignment, a copy into
// an optional. Moving is only right when the source belongs to the procedure
// and no path from the copy reads it again; the copy staying unmodified does
// not imply that.

namespace move_advice {

void use_string(const std::string& s);
void use_strings(const std::string& a, const std::string& b);
void use_int(int i);
void use_size(std::size_t n);
void may_throw();
std::string make_string();

struct Config {
  std::string name;
};
void use_config(const Config& c);
Config make_config();

struct Names {
  std::string first;
  std::string second;
};
Names make_names();

struct Record {
  std::string name;
  int count;
};
void use_record(const Record& r);
Record make_record();

void arm_source_read_later_ok(bool c) {
  std::string local = make_string();
  std::string m = c ? local : "x";
  use_string(m);
  use_string(local);
}

// `c ? std::move(local) : "x"` avoids the copy
void arm_source_not_read_later_bad(bool c) {
  std::string local = make_string();
  std::string m = c ? local : "x";
  use_string(m);
}

void arm_field_object_read_later_ok(bool c) {
  Config cfg = make_config();
  std::string m = c ? cfg.name : "x";
  use_string(m);
  use_config(cfg);
}

// the next iteration reads `sep` again, but the analysis follows a loop for a
// bounded number of iterations and no path it explores reads `sep` after the
// copy made in the last of them
void FP_arm_read_next_iteration(const std::vector<std::string>& lines) {
  std::string sep = make_string();
  for (const auto& line : lines) {
    std::string next = line.empty() ? sep : std::string("x");
    use_string(next);
  }
}

// each iteration has its own `sep`, which nothing reads after the copy
void arm_declared_in_loop_bad(const std::vector<std::string>& lines) {
  for (const auto& line : lines) {
    std::string sep = make_string();
    std::string next = line.empty() ? sep : std::string("x");
    use_string(next);
  }
}

// the copy on the longer path is the same copy, not a later read of `local`
void arm_after_uneven_branch_bad(bool b, bool c) {
  std::string local = make_string();
  if (b) {
    use_string(local);
    use_string(local);
  }
  std::string m = c ? local : "x";
  use_string(m);
}

// the caller's object, and `const`
void arm_through_pointer_to_const_ok(bool c, const Config* cfg) {
  std::string m = c ? cfg->name : "x";
  use_string(m);
}

// the caller's object
void arm_through_pointer_ok(bool c, Config* cfg) {
  std::string m = c ? cfg->name : "x";
  use_string(m);
}

void assigned_source_read_later_ok() {
  std::string local = make_string();
  std::string x;
  x = local;
  use_string(x);
  use_string(local);
}

// `x = std::move(local)` avoids the copy
void assigned_source_not_read_later_bad() {
  std::string local = make_string();
  std::string x;
  x = local;
  use_string(x);
}

void assigned_through_pointer_ok(Config* cfg) {
  std::string x;
  x = cfg->name;
  use_string(x);
}

#if __cplusplus >= 201703L
void use_optional(const std::optional<std::string>& o);

void optional_from_source_read_later_ok() {
  std::string local = make_string();
  std::optional<std::string> o = local;
  use_optional(o);
  use_string(local);
}

void optional_from_source_not_read_later_bad() {
  std::string local = make_string();
  std::optional<std::string> o = local;
  use_optional(o);
}
#endif

// `local` is only read on the path that does not copy it
void assigned_source_read_on_other_path_bad(bool c) {
  std::string local = make_string();
  if (c) {
    std::string x;
    x = local;
    use_string(x);
  }
  if (!c) {
    use_string(local);
  }
}

void assigned_source_read_in_same_call_ok() {
  std::string local = make_string();
  std::string x;
  use_strings((x = local), local);
}

// a field of the source is read without any call on the source
void assigned_record_field_tested_later_ok() {
  Record record = make_record();
  Record copy;
  copy = record;
  use_record(copy);
  if (record.count > 0) {
    use_int(record.count);
  }
}

// the handler reads `local`, but the analysis does not follow C++ exceptions
void FP_assigned_source_read_in_handler() {
  std::string local = make_string();
  std::string x;
  try {
    x = local;
    use_string(x);
    may_throw();
  } catch (...) {
    use_string(local);
  }
}

void read_one_of(bool first, const Names& names) {
  if (first) {
    use_string(names.first);
  } else {
    use_string(names.second);
  }
}

// with `false` the callee reads `names.second` only
void assigned_field_read_on_infeasible_callee_path_bad() {
  Names names = make_names();
  std::string x;
  x = names.first;
  read_one_of(false, names);
  use_string(x);
}

void assigned_field_read_on_feasible_callee_path_ok() {
  Names names = make_names();
  std::string x;
  x = names.first;
  read_one_of(true, names);
  use_string(x);
}

const std::string& same_string(const std::string& s) { return s; }

const std::string& read_and_return(const std::string& s) {
  use_string(s);
  return s;
}

// the callee returns its reference without reading through it
void assigned_source_borrowed_by_callee_bad() {
  std::string local = make_string();
  std::string x;
  x = local;
  same_string(local);
  use_string(x);
}

void assigned_source_read_through_callee_reference_ok() {
  std::string local = make_string();
  std::string x;
  x = local;
  read_and_return(local);
  use_string(x);
}

void use_names(const Names& names);

const std::string& first_of(const Names& names) { return names.first; }

// the callee computes the address of a field without reading it
void assigned_record_field_address_taken_by_callee_bad() {
  Names names = make_names();
  Names copy;
  copy = names;
  first_of(names);
  use_names(copy);
}

// `p` points to `local`, which this procedure owns and does not read again
void assigned_through_rebound_pointer_bad(std::string* p) {
  std::string local = make_string();
  p = &local;
  std::string x;
  x = *p;
  use_string(x);
}

// the caller's object, through a local reference
void assigned_through_local_reference_ok(std::string* p) {
  std::string& alias = *p;
  std::string x;
  x = alias;
  use_string(x);
}

// `empty()` observes the source, which moving would change
void assigned_source_emptiness_tested_later_ok() {
  std::string local = make_string();
  std::string x;
  x = local;
  if (!local.empty()) {
    use_string(x);
  }
}

struct Logger {
  const std::string& text;
  ~Logger() { use_string(text); }
};

// the destructor of `logger` reads `local` after the copy
void assigned_source_read_by_destructor_ok() {
  std::string local = make_string();
  Logger logger{local};
  std::string x;
  x = local;
  use_string(x);
}

// the callee copies into its return value: returning a reference avoids that
// copy, whoever owns the source and whatever the caller reads afterwards
std::string name_of(const Config& config) { return config.name; }

void returned_copy_of_borrowed_source_bad(bool c, const Config& config) {
  std::string m = c ? name_of(config) : std::string("x");
  use_string(m);
  use_string(config.name);
}

void returned_copy_of_owned_source_bad(bool c) {
  Config config = make_config();
  std::string m = c ? name_of(config) : std::string("x");
  use_string(m);
  use_string(config.name);
}

// `const std::string& t = s;` would do; making the copy reads the fields that
// model a string, e.g. its length, whose values a copy shares with what it was
// copied from
void copy_of_argument_bad(const std::string& s) {
  std::string t = s;
  use_string(t);
}

// Before C++17 an arm is first copied into a temporary, which the checks for
// copies into intermediates decide.
#if __cplusplus >= 201703L
// reading the copy is not reading `local`
void arm_copy_read_by_callee_bad(bool c) {
  std::string local = make_string();
  std::string m = c ? local : "x";
  copy_of_argument_bad(m);
}

void arm_source_read_on_other_path_bad(bool c) {
  std::string local = make_string();
  std::string m = c ? local : "x";
  use_string(m);
  if (!c) {
    use_string(local);
  }
}

// reading another field does not read the one moved from
void arm_sibling_field_read_later_bad(bool c) {
  Names names = make_names();
  std::string m = c ? names.first : "x";
  use_string(m);
  use_string(names.second);
}

void arm_sibling_field_read_by_lambda_bad(bool c) {
  Names names = make_names();
  std::string m = c ? names.first : "x";
  use_string(m);
  auto read_second = [&names] { use_string(names.second); };
  read_second();
}

void arm_same_field_read_later_ok(bool c) {
  Names names = make_names();
  std::string m = c ? names.first : "x";
  use_string(m);
  use_string(names.first);
}

void arm_source_read_through_alias_ok(bool c) {
  std::string local = make_string();
  std::string& alias = local;
  std::string m = c ? local : "x";
  use_string(m);
  use_string(alias);
}

void arm_source_read_by_lambda_ok(bool c) {
  std::string local = make_string();
  auto read_local = [&local] { use_string(local); };
  std::string m = c ? local : "x";
  use_string(m);
  read_local();
}

void arm_record_field_loaded_later_ok(bool c) {
  Record record = make_record();
  Record copy = c ? record : Record{};
  use_record(copy);
  use_int(record.count);
}

void arm_field_sibling_loaded_later_bad(bool c) {
  Record record = make_record();
  std::string m = c ? record.name : "x";
  use_string(m);
  use_int(record.count);
}

void arm_field_read_on_infeasible_callee_path_bad(bool c) {
  Names names = make_names();
  std::string m = c ? names.first : "x";
  read_one_of(false, names);
  use_string(m);
}

void arm_field_read_on_feasible_callee_path_ok(bool c) {
  Names names = make_names();
  std::string m = c ? names.first : "x";
  read_one_of(true, names);
  use_string(m);
}

void arm_source_returned_by_lambda_bad(bool c) {
  auto same = [](const std::string& s) -> const std::string& { return s; };
  std::string local = make_string();
  std::string m = c ? local : "x";
  same(local);
  use_string(m);
}

void arm_through_rebound_pointer_bad(bool c, std::string* p) {
  std::string local = make_string();
  p = &local;
  std::string m = c ? *p : "x";
  use_string(m);
}

// the caller's object, through a local pointer
void arm_through_local_pointer_alias_ok(bool c, std::string* p) {
  std::string* alias = p;
  std::string m = c ? *alias : "x";
  use_string(m);
}

void arm_source_size_read_later_ok(bool c) {
  std::string local = make_string();
  std::string m = c ? local : "x";
  use_int(static_cast<int>(local.size()));
  use_string(m);
}

// the length of the copy is not the length of the source, though the model of a
// string gives them the same value
void arm_copy_length_read_later_bad(bool c) {
  std::string local = make_string();
  std::string m = c ? local : "x";
  use_size(m.length());
}

void arm_source_read_by_destructor_ok(bool c) {
  std::string local = make_string();
  Logger logger{local};
  std::string m = c ? local : "x";
  use_string(m);
}
#endif

// the remedy is a reference, `const std::string& x = local;`, which a later
// read of `local` does not affect
void plain_source_read_later_bad() {
  std::string local = make_string();
  std::string x = local;
  use_string(x);
  use_string(local);
}

} // namespace move_advice
