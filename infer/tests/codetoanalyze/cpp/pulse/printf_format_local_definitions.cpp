/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// File-local functions with the exact prototypes of the C library's printf,
// vsprintf and vsnprintf are still not the library functions. This file does
// not include <cstdio>, so they are the only functions of these names here.

#include <cstdarg>
#include <cstddef>

static int printf(const char* optional, ...) { return optional != nullptr; }

static int vsprintf(char* buffer, const char* optional, va_list) {
  return buffer != nullptr && optional != nullptr;
}

static int vsnprintf(char*, std::size_t size, const char* optional, va_list) {
  return size == 0 || optional != nullptr;
}

int local_printf_null_ok() { return printf(nullptr, 1); }

int forward_local_vsprintf(char* buffer, const char* format, ...) {
  va_list args;
  va_start(args, format);
  int result = vsprintf(buffer, format, args);
  va_end(args);
  return result;
}

int local_vsprintf_null_ok() {
  char buffer[16];
  return forward_local_vsprintf(buffer, nullptr);
}

int forward_local_vsnprintf(char* buffer,
                            std::size_t size,
                            const char* format,
                            ...) {
  va_list args;
  va_start(args, format);
  int result = vsnprintf(buffer, size, format, args);
  va_end(args);
  return result;
}

int local_vsnprintf_null_ok() {
  char buffer[16];
  return forward_local_vsnprintf(buffer, sizeof(buffer), nullptr);
}

void local_printf_then_null_deref_bad() {
  printf(nullptr, 1);
  int* p = nullptr;
  *p = 0;
}
