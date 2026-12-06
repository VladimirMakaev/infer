/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Functions named like the C library's printf, vsprintf and vsnprintf but with
// another signature are not the library functions, whether their parameters are
// integers, pointers or references: their arguments carry no requirement on the
// format, and a call to them must not stop the analysis.

#include <cstdarg>
#include <cstddef>
#include <cstdio>

static int printf(const char*, int flags) { return flags; }
static int vsprintf(char*, const char*, int flags) { return flags; }
static int vsnprintf(char*, std::size_t, const char*, int flags) {
  return flags;
}

struct Options {
  int flags;
};

static int printf(const Options* options, ...) {
  return options != nullptr ? options->flags : 0;
}
static int vsprintf(char*, const char*, int* flags) {
  return flags != nullptr ? *flags : 0;
}
static int vsnprintf(char*, std::size_t, const char*, const Options& options) {
  return options.flags;
}

int printf_overload_null_format_ok() {
  return printf(static_cast<const char*>(nullptr), 1);
}

int vsprintf_overload_null_format_ok() {
  char buffer[16];
  return vsprintf(buffer, nullptr, 1);
}

int vsnprintf_overload_null_format_ok() {
  return vsnprintf(nullptr, 0, nullptr, 1);
}

void printf_overload_then_null_deref_bad() {
  printf(static_cast<const char*>(nullptr), 1);
  int* p = nullptr;
  *p = 0;
}

int printf_pointer_overload_null_ok() {
  return printf(static_cast<const Options*>(nullptr));
}

int vsprintf_pointer_overload_null_format_ok() {
  char buffer[16];
  return vsprintf(buffer, nullptr, static_cast<int*>(nullptr));
}

int vsnprintf_reference_overload_null_format_ok() {
  Options options{1};
  return vsnprintf(nullptr, 0, nullptr, options);
}

void vsprintf_pointer_overload_then_null_deref_bad() {
  char buffer[16];
  vsprintf(buffer, nullptr, static_cast<int*>(nullptr));
  int* p = nullptr;
  *p = 0;
}

void vsnprintf_reference_overload_then_null_deref_bad() {
  Options options{1};
  vsnprintf(nullptr, 0, nullptr, options);
  int* p = nullptr;
  *p = 0;
}

// the library functions, called from the same file

int printf_library_null_format_bad() { return std::printf(nullptr); }

int forward_vsnprintf_library(char* buffer,
                              std::size_t size,
                              const char* format,
                              ...) {
  va_list args;
  va_start(args, format);
  int result = vsnprintf(buffer, size, format, args);
  va_end(args);
  return result;
}

int vsnprintf_library_null_format_bad() {
  char buffer[16];
  return forward_vsnprintf_library(buffer, sizeof(buffer), nullptr);
}

int vsnprintf_library_literal_format_ok() {
  char buffer[16];
  return forward_vsnprintf_library(buffer, sizeof(buffer), "%d", 1);
}
