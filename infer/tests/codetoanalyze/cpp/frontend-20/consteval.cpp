/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

consteval int square(int x) { return x * x; }

int immediate_invocation() { return square(3); }

struct squared {
  int value;
  consteval squared(int x) : value(x * x) {}
};

int use_squared(squared s);

// the constructor runs at compile time, the call that receives its value at run time
int immediate_construction() { return use_squared(3); }

struct pair_of {
  int first;
  int second;
};

constexpr pair_of make_pair_of(int x) { return {x, x + 1}; }

// a constexpr call outside a constant context runs at run time
int runtime_construction(int x) { return make_pair_of(x).second; }

enum class field_kind { plain, replacement };

constexpr field_kind kind_of(const char* s) {
  return s[0] == '{' ? field_kind::replacement : field_kind::plain;
}

// the initializer of a constexpr variable runs at compile time: its calls are marked
int constexpr_initializer() {
  constexpr pair_of p = make_pair_of(4);
  constexpr field_kind kind = kind_of("{}");
  return kind == field_kind::replacement ? p.second : p.first;
}

// the same calls in initializers that are not constexpr run at run time: not marked
int runtime_initializer() {
  pair_of p = make_pair_of(4);
  field_kind kind = kind_of("{}");
  return kind == field_kind::replacement ? p.second : p.first;
}
