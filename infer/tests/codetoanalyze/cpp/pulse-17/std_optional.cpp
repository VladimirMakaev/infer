/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <optional>
#include <vector>
#include <memory>
#include <string>

int std_not_none_ok() {
  std::optional<int> foo{5};
  return foo.value();
}

int std_not_none_check_value_ok() {
  std::optional<int> foo{5};
  int x = foo.value();
  if (x != 5) {
    std::optional<int> foo{std::nullopt};
    return foo.value();
  }
  return x;
}

int std_none_check_ok() {
  std::optional<int> foo{std::nullopt};
  if (foo) {
    return foo.value();
  }
  return -1;
}

int std_none_check_has_value_ok() {
  std::optional<int> foo{std::nullopt};
  if (foo.has_value()) {
    return foo.value();
  }
  return -1;
}

int std_none_no_check_bad() {
  std::optional<int> foo{std::nullopt};
  return foo.value();
}

int std_none_copy_ok() {
  std::optional<int> foo{5};
  std::optional<int> bar{foo};
  return bar.value();
}

int std_none_copy_bad() {
  std::optional<int> foo{std::nullopt};
  std::optional<int> bar{foo};
  return bar.value();
}

int std_assign_ok() {
  std::optional<int> foo{5};
  std::optional<int> bar{foo};
  foo = std::nullopt;
  return bar.value();
}

int std_assign_bad() {
  std::optional<int> foo{std::nullopt};
  std::optional<int> bar{5};
  int sum = bar.value();
  bar = foo;
  sum += bar.value();
  return sum;
}

int std_assign2_bad() {
  std::optional<int> foo{5};
  int sum = foo.value();
  foo = std::nullopt;
  sum += foo.value();
  return sum;
}

int std_reset_bad() {
  std::optional<int> foo{5};
  int sum = foo.value();
  foo.reset();
  sum += foo.value();
  return sum;
}

std::string std_reset_non_trivial_bad(const std::string& x) {
  std::optional<std::string> foo{x};
  foo.reset();
  return *foo;
}

int std_reset_then_assign_ok() {
  std::optional<int> foo{5};
  foo.reset();
  foo = 7;
  return foo.value();
}

int std_reset_check_has_value_ok() {
  std::optional<int> foo{5};
  foo.reset();
  if (foo.has_value()) {
    return foo.value();
  }
  return -1;
}

void reset_optional(std::optional<int>& foo) { foo.reset(); }

int std_reset_in_callee_bad() {
  std::optional<int> foo{5};
  reset_optional(foo);
  return *foo;
}

struct State {
  std::vector<int> vec;
};

void std_emplace(std::optional<State> state) {
  if (state) {
    state.emplace();
  }
  auto pos = state->vec.begin();
}

void std_operator_arrow_bad() { std_emplace(std::nullopt); }

struct StateHolder {
  std::optional<State> state;

  void reset_member_bad(bool force) {
    if (force) {
      state.reset();
    }
    auto pos = state->vec.begin();
  }
};

int std_value_or_check_empty_ok() {
  std::optional<int> foo{std::nullopt};
  if (foo.value_or(0) > 0) {
    return foo.value();
  }
  return -1;
}

int std_value_or_check_value_ok() {
  std::optional<int> foo{5};
  int x = foo.value_or(0);
  if (x != 5) {
    std::optional<int> foo{std::nullopt};
    return foo.value();
  }
  return -1;
}
std::optional<std::string> might_return_none(bool b, std::string x) {
  if (b) {
    return std::nullopt;
  }
  return x;
}

std::string reassing_non_empty_ok(const std::string& x) {
  std::optional<std::string> foo = might_return_none(true, x);
  if (!foo.has_value()) {
    foo = x;
  }

  return foo.value();
}

enum E { OP1, OP2 };

constexpr const char* envVar = "ENV_VAR";

E getEnum() {
  auto value = std::getenv(envVar);
  if (value) {
    return E::OP1;
  }

  return E::OP2;
}

std::optional<std::string> getOptionalValue() {
  auto value = std::getenv(envVar);
  if (value) {
    return std::string{value};
  }
  return std::nullopt;
}

std::optional<std::string> FP_cannot_be_empty() {
  if (getEnum() == E::OP1) {
    return getOptionalValue().value();
  }
  return std::nullopt;
}

std::string inside_try_catch_ok(const std::string& x) {
  std::optional<std::string> foo = might_return_none(true, x);
  try {
    return foo.value();
  } catch (...) {
    return "";
  }
}

int unknown_pure();

std::optional<std::string> get_value_pure() {
  if (unknown_pure()) {
    return std::optional<std::string>{"Godzilla"};
  }
  return std::nullopt;
}

std::string call_get_value_pure_twice_ok() {
  if (get_value_pure().has_value()) {
    return *get_value_pure();
  }
  return "";
}

namespace call_operator {
// empty optional accesses that depend on tests of their inputs are suppressed in lambdas...
int empty_optional_access_in_lambda_ok(int y) {
  auto f = [](int x) {
    std::optional<int> o;
    if (x > 0) {
      return x;
    }
    return *o;
  };
  return f(y);
}

int empty_optional_access_in_generic_lambda_ok(int y) {
  auto f = [](auto x) {
    std::optional<int> o;
    if (x > 0) {
      return x;
    }
    return *o;
  };
  return f(y);
}

// ... but not in the call operator of other classes
struct EmptyOptionalAccess_bad {
  int operator()(int x) const {
    std::optional<int> o;
    if (x > 0) {
      return x;
    }
    return *o;
  }
};

int empty_optional_access_in_functor_in_lambda_bad(int y) {
  auto f = [](int x) {
    struct EmptyOptionalAccess {
      int operator()(int x) const {
        std::optional<int> o;
        if (x > 0) {
          return x;
        }
        return *o;
      }
    };
    return EmptyOptionalAccess{}(x);
  };
  return f(y);
}

// accesses after tests of captured values, of pointers the lambda dereferences,
// or of results of unknown calls are suppressed in lambdas too
int empty_optional_access_on_capture_in_lambda_ok(int y) {
  auto f = [y]() {
    std::optional<int> o;
    if (y > 0) {
      return y;
    }
    return *o;
  };
  return y > 0 ? f() : 0;
}

int empty_optional_access_on_non_null_capture_in_lambda_ok(int* p) {
  auto f = [p]() {
    if (p != nullptr) {
      int value = *p;
      std::optional<int> o;
      return value + o.value();
    }
    return 0;
  };
  return p == nullptr ? f() : 0;
}

int empty_optional_access_on_non_null_parameter_in_lambda_ok(int* p) {
  auto f = [](int* q) {
    if (q != nullptr) {
      int value = *q;
      std::optional<int> o;
      return value + o.value();
    }
    return 0;
  };
  return p == nullptr ? f(p) : 0;
}

int empty_optional_access_on_distinct_parameters_in_lambda_ok(int* p) {
  auto f = [](int* a, int* b) {
    if (a != b) {
      int sum = *a + *b;
      std::optional<int> o;
      return sum + o.value();
    }
    return 0;
  };
  return f(p, p);
}

[[gnu::const]] bool unknown_mode();

int empty_optional_access_on_unknown_result_in_lambda_ok() {
  auto f = []() {
    if (unknown_mode()) {
      return 0;
    }
    std::optional<int> o;
    return o.value();
  };
  return unknown_mode() ? f() : 0;
}

// ... also when the test is in a callee whose summary forgets it
bool unknown_mode_by_branch() {
  if (unknown_mode()) {
    return true;
  }
  return false;
}

int empty_optional_access_on_forwarded_unknown_result_in_lambda_ok() {
  auto f = []() {
    if (unknown_mode_by_branch()) {
      return 0;
    }
    std::optional<int> o;
    return o.value();
  };
  return unknown_mode() ? f() : 0;
}

std::optional<int> value_on_unknown_mode() {
  if (unknown_mode()) {
    return 42;
  }
  return std::nullopt;
}

int empty_optional_from_callee_on_unknown_result_in_lambda_ok() {
  auto f = []() { return value_on_unknown_mode().value(); };
  return unknown_mode() ? f() : 0;
}

int empty_optional_from_lambda_on_unknown_result_in_lambda_ok() {
  auto f = []() {
    auto get = []() {
      if (unknown_mode()) {
        return std::optional<int>{42};
      }
      return std::optional<int>{};
    };
    return get().value();
  };
  return unknown_mode() ? f() : 0;
}

[[noreturn]] void stop_execution();

void check_positive(int value) {
  if (value <= 0) {
    stop_execution();
  }
}

int empty_optional_after_unknown_result_and_check(int value) {
  if (unknown_mode()) {
    return 0;
  }
  check_positive(value);
  std::optional<int> o;
  return o.value();
}

int latent_empty_optional_access_on_unknown_result_in_lambda_ok() {
  auto f = []() { return empty_optional_after_unknown_result_and_check(1); };
  return unknown_mode() ? f() : 0;
}

[[gnu::const]] int unknown_level_a();
[[gnu::const]] int unknown_level_b();

bool different_unknown_levels() {
  if (unknown_level_a() == unknown_level_b()) {
    return false;
  }
  return true;
}

int empty_optional_access_on_equal_unknown_results_in_lambda_ok() {
  auto f = []() {
    if (different_unknown_levels()) {
      return 0;
    }
    std::optional<int> o;
    return o.value();
  };
  return different_unknown_levels() ? f() : 0;
}

// an empty optional access on a path that tests no such value happens every
// time the lambda runs
int unconditional_empty_optional_access_in_lambda_bad() {
  auto f = []() {
    std::optional<int> o;
    return o.value();
  };
  return f();
}

int unconditional_empty_optional_access_in_generic_lambda_bad(int y) {
  auto f = [](auto x) {
    std::optional<int> o;
    return x + *o;
  };
  return f(y);
}

int empty_optional_access_after_test_of_local_in_lambda_bad() {
  auto f = []() {
    std::optional<int> o;
    if (!o.has_value()) {
      return *o;
    }
    return 0;
  };
  return f();
}

bool known_mode() { return false; }

int empty_optional_access_after_known_result_in_lambda_bad() {
  auto f = []() {
    if (known_mode()) {
      return 0;
    }
    std::optional<int> o;
    return o.value();
  };
  return f();
}

int empty_optional_after_check(int value) {
  check_positive(value);
  std::optional<int> o;
  return o.value();
}

int latent_empty_optional_access_on_known_argument_in_lambda_bad() {
  auto f = []() { return empty_optional_after_check(1); };
  return f();
}

// latent issues of lambdas are reported in callers that make them manifest
int empty_optional_access_after_index_in_lambda_bad() {
  std::string str("abc");
  auto f = [](const std::string& s) {
    char first = s[0];
    std::optional<int> o;
    return first + o.value();
  };
  return f(str);
}

int empty_optional_argument_to_lambda_bad() {
  auto f = [](const std::optional<int>& o) { return *o; };
  return f(std::nullopt);
}
} // namespace call_operator

// an empty optional must not be confused with null pointers on the same path

int std_null_deref_after_nullopt_bad() {
  std::optional<int> foo;
  int* p = nullptr;
  return *p;
}

int std_copy_shared_ptr_after_nullopt_ok(const std::shared_ptr<int>& sp,
                                         std::optional<int>& foo) {
  foo = std::nullopt;
  std::shared_ptr<int> copy = sp;
  return *copy;
}

int std_null_deref_after_reset_bad() {
  std::optional<int> foo{5};
  foo.reset();
  int* p = nullptr;
  return *p;
}

int std_copy_shared_ptr_after_reset_ok(const std::shared_ptr<int>& sp,
                                       std::optional<int>& foo) {
  foo.reset();
  std::shared_ptr<int> copy = sp;
  return *copy;
}

int std_destroy_empty_ok() {
  std::optional<std::string> foo;
  return 0;
}

std::optional<int> unknown_optional();

void fill_optional(std::optional<int>& foo);

int lazy_fill(std::optional<int>& foo) {
  if (!foo) {
    fill_optional(foo);
  }
  return *foo;
}

int std_lazy_fill_empty_ok() {
  std::optional<int> foo;
  return lazy_fill(foo);
}

// accessing the value shows that the optional is not empty on that path

int std_deref_then_copy_ok() {
  std::optional<int> foo = unknown_optional();
  int x = *foo;
  std::optional<int> bar = foo;
  return x + *bar;
}

int std_deref_then_check_ok() {
  std::optional<int> foo = unknown_optional();
  int x = *foo;
  if (!foo.has_value()) {
    int* p = nullptr;
    return *p;
  }
  return x;
}

struct OptionalHolder {
  std::optional<int> value;
  void set(const std::optional<int>& foo) { value = foo; }
};

int deref_then_set(OptionalHolder& holder, const std::optional<int>& foo) {
  int x = *foo;
  holder.set(foo);
  return x + *foo;
}

int std_deref_then_set_empty_bad(OptionalHolder& holder) {
  std::optional<int> foo;
  return deref_then_set(holder, foo);
}

int std_deref_then_set_unknown_ok(OptionalHolder& holder) {
  std::optional<int> foo = unknown_optional();
  return deref_then_set(holder, foo);
}

int* get_pointer_or_null(std::optional<int>& foo) {
  return foo ? &*foo : nullptr;
}

int deref_then_get_pointer(std::optional<int>& foo) {
  int x = *foo;
  return x + *get_pointer_or_null(foo);
}

int deref_then_get_pointer_unknown_ok() {
  std::optional<int> foo = unknown_optional();
  return deref_then_get_pointer(foo);
}

const char* c_str_or_null(const std::optional<std::string>& foo) {
  return foo ? foo->c_str() : nullptr;
}

std::size_t size_then_c_str(const std::optional<std::string>& foo) {
  std::size_t n = foo->size();
  return n + c_str_or_null(foo)[0];
}

std::optional<std::string> unknown_optional_string();

std::size_t size_then_c_str_unknown_ok() {
  std::optional<std::string> foo = unknown_optional_string();
  return size_then_c_str(foo);
}

std::size_t std_size_then_c_str_empty_bad() {
  std::optional<std::string> foo;
  return size_then_c_str(foo);
}

const int* value_pointer_or_null(const std::optional<int>& foo) {
  return foo ? &foo.value() : nullptr;
}

int value_then_value_pointer(const std::optional<int>& foo) {
  int x = foo.value();
  return x + *value_pointer_or_null(foo);
}

int value_then_value_pointer_unknown_ok() {
  std::optional<int> foo = unknown_optional();
  return value_then_value_pointer(foo);
}

int access(const std::optional<int>& foo) { return *foo; }

int std_access_in_callee_then_check_ok() {
  std::optional<int> foo = unknown_optional();
  int x = access(foo);
  if (!foo) {
    int* p = nullptr;
    return *p;
  }
  return x;
}

struct OptionalMember {
  std::optional<int> value;

  int access_after_branches_bad(bool b0, bool b1, bool b2, bool b3, bool b4) {
    int x = 0;
    if (b0) {
      x += 1;
    }
    if (b1) {
      x += 2;
    }
    if (b2) {
      x += 4;
    }
    if (b3) {
      x += 8;
    }
    if (b4) {
      x += 16;
    }
    int y = *value;
    if (x == 30) {
      int* p = nullptr;
      return *p + y;
    }
    return y;
  }
};

// testing an optional in a callee must not make unrelated issues latent

struct OptionalConfig {
  std::optional<int> timeout;
  int get_timeout() const { return timeout ? *timeout : 30; }
  std::optional<int> get() const { return timeout; }
};

int std_null_deref_after_checking_getter_bad(const OptionalConfig& config) {
  int t = config.get_timeout();
  int* p = nullptr;
  return t + *p;
}

int std_null_deref_after_copying_getter_bad(const OptionalConfig& config) {
  std::optional<int> t = config.get();
  int* p = nullptr;
  return *p;
}

int std_null_deref_if_both_empty_bad(const std::optional<int>& foo,
                                     const std::optional<int>& bar) {
  if (!foo && !bar) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
