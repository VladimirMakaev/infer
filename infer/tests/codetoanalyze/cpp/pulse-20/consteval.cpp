/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits>

namespace consteval_call {

consteval int int_digits() { return std::numeric_limits<int>::digits; }

void immediate_invocation_ok() {
  int* p = nullptr;
  if (int_digits() != 31) {
    *p = 1;
  }
}

void immediate_invocation_bad() {
  int* p = nullptr;
  if (int_digits() == 31) {
    *p = 1;
  }
}

} // namespace consteval_call

namespace consteval_exits {

// Compile-time format checks in the style of fmt: a consteval constructor runs a check that calls
// a declared-only [[noreturn]] function on a malformed format string. A program in which that call
// is reached does not compile, so the call never happens at run time.
[[noreturn]] void report_error(const char* message);

// one normal post and three exits
constexpr void check_ends(const char* s, int n) {
  if (n == 0) {
    report_error("empty format");
  }
  if (s[0] == '}') {
    report_error("leading '}'");
  }
  if (s[n - 1] == '{') {
    report_error("trailing '{'");
  }
  if (s[n - 1] == '\\') {
    report_error("trailing escape");
  }
}

// the loop is unrolled only a few times, so on a longer string this check has no normal post
constexpr void check_braces(const char* s, int n) {
  for (int i = 0; i < n; ++i) {
    if (s[i] == '{') {
      if (i + 1 >= n) {
        report_error("unterminated replacement field");
      }
      if (s[i + 1] != '}') {
        report_error("invalid replacement field");
      }
      ++i;
    } else if (s[i] == '}') {
      if (i + 1 >= n || s[i + 1] != '}') {
        report_error("unmatched '}'");
      }
      ++i;
    }
  }
}

struct checked_format {
  const char* str;
  template <int N>
  consteval checked_format(const char (&s)[N]) : str(s) {
    check_ends(s, N - 1);
  }
};

struct runtime_format {
  const char* str;
  template <int N>
  constexpr runtime_format(const char (&s)[N]) : str(s) {
    check_ends(s, N - 1);
  }
};

struct braces_format {
  const char* str;
  int size;
  template <int N>
  consteval braces_format(const char (&s)[N]) : str(s), size(N - 1) {
    check_braces(s, N - 1);
  }
};

void print_checked(checked_format format, const char* arg);
void print_runtime(runtime_format format, const char* arg);
void print_braces(braces_format format, const char* arg);
void log_line(const char* message, const char* arg);
bool has_extension(const char* path, const char* extension);
const char* source_path();
const char* destination_path();

int g_buffer;

// No normal post of the check applies, so the call is applied as any other and the path ends at it.
// Continuing past it would need the fields the compiler computed: see the next test.
void FN_deref_after_braces_checked_print_bad() {
  int* p = nullptr;
  print_braces("loading {} now", source_path());
  *p = 1;
}

// the compiler computed size == 14
void braces_format_size_guard_ok() {
  braces_format format("loading {} now");
  if (format.size != 14) {
    int* p = nullptr;
    *p = 1;
  }
}

int* load_checked(const char* path) {
  if (has_extension(path, ".a")) {
    print_checked("opening {}", path);
    print_checked("loaded {}", path);
    return &g_buffer;
  }
  return nullptr;
}

int* load_runtime_checked(const char* path) {
  if (has_extension(path, ".a")) {
    print_runtime("opening {}", path);
    print_runtime("loaded {}", path);
    return &g_buffer;
  }
  return nullptr;
}

int* load_logged(const char* path) {
  if (has_extension(path, ".a")) {
    log_line("opening {}", path);
    log_line("loaded {}", path);
    return &g_buffer;
  }
  return nullptr;
}

// the exits of the compile-time checks must not crowd out the null return of the first load
int* deref_after_two_checked_loads_bad() {
  int* src = load_checked(source_path());
  int* dst = load_checked(destination_path());
  *src = 1;
  return dst;
}

int* deref_after_two_logged_loads_bad() {
  int* src = load_logged(source_path());
  int* dst = load_logged(destination_path());
  *src = 1;
  return dst;
}

// the same checks run at run time can fail, and their exits still fill the disjunct limit before
// the null return of the first load
int* FN_deref_after_two_runtime_checked_loads_bad() {
  int* src = load_runtime_checked(source_path());
  int* dst = load_runtime_checked(destination_path());
  *src = 1;
  return dst;
}

// a check without exits and without a normal post: nothing to drop, so applied as before
struct counted {
  int size;
  consteval counted() : size(0) {
    for (int i = 0; i < 16; ++i) {
      ++size;
    }
  }
};

bool has_channel(int channel);

int* load_counted() {
  if (has_channel(1)) {
    counted c;
    return &g_buffer;
  }
  if (has_channel(2)) {
    counted c;
    return &g_buffer;
  }
  if (has_channel(3)) {
    counted c;
    return &g_buffer;
  }
  if (has_channel(4)) {
    counted c;
    return &g_buffer;
  }
  return nullptr;
}

int* deref_after_two_counted_loads_bad() {
  int* src = load_counted();
  int* dst = load_counted();
  *src = 1;
  return dst;
}

struct checked_width {
  int value;
  constexpr checked_width(int width) : value(width) {
    if (width < 0) {
      report_error("negative width");
    }
  }
};

// called at run time, the constexpr constructor does not return
void runtime_check_failure_ends_path_ok() {
  int* p = nullptr;
  checked_width width(-1);
  *p = width.value;
}

} // namespace consteval_exits
