/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <vector>

// A check macro that calls a lambda. When the check fails, the lambda calls a
// failure handler that can stop the program in many ways (formatting and
// logging before aborting), so the lambda has many paths that stop and one
// that returns. The code after a passing check must still be analysed.
namespace check_failure_continuation {

[[noreturn]] void stop(int how);
int current_sink();

[[noreturn]] void report_check_failure(int sink) {
  switch (sink) {
    case 0:
      stop(0);
    case 1:
      stop(1);
    case 2:
      stop(2);
    case 3:
      stop(3);
    case 4:
      stop(4);
    case 5:
      stop(5);
    case 6:
      stop(6);
    case 7:
      stop(7);
    case 8:
      stop(8);
    case 9:
      stop(9);
    case 10:
      stop(10);
    case 11:
      stop(11);
    case 12:
      stop(12);
    case 13:
      stop(13);
    case 14:
      stop(14);
    case 15:
      stop(15);
    case 16:
      stop(16);
    case 17:
      stop(17);
    case 18:
      stop(18);
    case 19:
      stop(19);
    case 20:
      stop(20);
    case 21:
      stop(21);
    default:
      stop(-1);
  }
}

#define CHECK_EQ(a, b)                          \
  [&](const size_t& lhs, const size_t& rhs) {   \
    if (!(lhs == rhs)) {                        \
      report_check_failure(current_sink());     \
    }                                           \
  }(a, b)

template <typename T>
class Result {
  int code_;
  bool has_value_;
  T value_;

 public:
  bool success() const { return code_ >= 0; }
  // checked access: one more path that stops before the check below
  T& value() {
    if (!has_value_) {
      stop(-2);
    }
    return value_;
  }
};

struct Request {
  std::string id;
};

Result<std::vector<int>> load(Request request, const std::vector<int>& ids);
bool send(Request request);

// the copy into [send] is the last use of [request], not the one into [load]
bool copy_after_passing_check_bad(Request request, const std::vector<int>& ids) {
  auto result = load(request, ids);
  if (!result.success()) {
    return false;
  }
  CHECK_EQ(result.value().size(), ids.size());
  return send(request);
}

// [request] is read after the check, so it cannot be moved into [load]
bool read_after_passing_check_ok(Request request, const std::vector<int>& ids) {
  auto result = load(request, ids);
  if (!result.success()) {
    return false;
  }
  CHECK_EQ(result.value().size(), ids.size());
  return request.id.empty();
}

// the same check written inline
bool copy_after_inline_check_bad(Request request, const std::vector<int>& ids) {
  auto result = load(request, ids);
  if (!result.success()) {
    return false;
  }
  if (!(result.value().size() == ids.size())) {
    report_check_failure(current_sink());
  }
  return send(request);
}

void null_deref_after_passing_check_bad(Result<std::vector<int>>& result,
                                        size_t n) {
  CHECK_EQ(result.value().size(), n);
  int* p = nullptr;
  *p = 42;
}

// the exits of the first check are still there at the second one
void null_deref_after_two_passing_checks_bad(size_t a, size_t b, size_t c) {
  CHECK_EQ(a, b);
  CHECK_EQ(b, c);
  int* p = nullptr;
  *p = 42;
}

// the exits of both branches meet before the last check
void null_deref_after_checks_on_both_branches_bad(bool x, size_t a, size_t b) {
  if (x) {
    CHECK_EQ(a, b);
  } else {
    CHECK_EQ(b, a);
  }
  CHECK_EQ(a, b);
  int* p = nullptr;
  *p = 42;
}

// a check that always fails still ends the path
void null_deref_after_failing_check_ok(Result<std::vector<int>>& result) {
  size_t n = result.value().size();
  CHECK_EQ(n, n + 1);
  int* p = nullptr;
  *p = 42;
}

} // namespace check_failure_continuation

// The path through a passing check is kept now, but it must not take the place
// of a path that was analysed already: the path around the check still finds
// its null dereference, although the kept path then stops in many ways in
// [exit_if_zero].
int* dangerous(); // returns null on some paths (suite option)

namespace check_failure_sibling {

[[noreturn]] void stop(int reason);
int selector();

#define STOP(n) \
  case n:       \
    stop(n)
[[noreturn]] void dispatch(int x) {
  switch (x) {
    STOP(0);
    STOP(1);
    STOP(2);
    STOP(3);
    STOP(4);
    STOP(5);
    STOP(6);
    STOP(7);
    STOP(8);
    STOP(9);
    STOP(10);
    STOP(11);
    STOP(12);
    STOP(13);
    STOP(14);
    STOP(15);
    STOP(16);
    STOP(17);
    STOP(18);
    STOP(19);
    STOP(20);
    STOP(21);
    default:
      stop(-1);
  }
}

struct Result {
  bool has_value;
  size_t n;
  size_t value() {
    if (!has_value)
      stop(-2);
    return n;
  }
};

#define CHECK_SIZE_EQ(a, b)                   \
  [&](const size_t& lhs, const size_t& rhs) { \
    if (lhs != rhs)                           \
      dispatch(selector());                   \
  }(a, b)

void exit_if_zero(int key) {
  if (!key)
    dispatch(selector());
}

void null_deref_on_path_around_check_bad(Result& result, size_t n) {
  int key = 1;
  if (selector()) {
    CHECK_SIZE_EQ(result.value(), n);
    key = 0;
  }
  exit_if_zero(key);
  *dangerous() = 42;
}

void null_deref_control_bad() { *dangerous() = 42; }

} // namespace check_failure_sibling
