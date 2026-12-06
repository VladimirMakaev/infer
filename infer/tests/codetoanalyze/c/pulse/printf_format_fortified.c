/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The fortified vsnprintf and vsprintf of bionic are static functions, but
// they are the library functions all the same and require a valid format.

#include <stdio.h>

#include "bionic/bits/fortify/stdio.h"

int forward_fortified_vsnprintf(char* buffer,
                                size_t size,
                                const char* format,
                                ...) {
  va_list args;
  va_start(args, format);
  int result = vsnprintf(buffer, size, format, args);
  va_end(args);
  return result;
}

int forward_fortified_vsprintf(char* buffer, const char* format, ...) {
  va_list args;
  va_start(args, format);
  int result = vsprintf(buffer, format, args);
  va_end(args);
  return result;
}

int fortified_vsnprintf_null_format_bad(void) {
  char buffer[16];
  return forward_fortified_vsnprintf(buffer, sizeof(buffer), NULL);
}

int fortified_vsprintf_null_format_bad(void) {
  char buffer[16];
  return forward_fortified_vsprintf(buffer, NULL);
}

int fortified_vsnprintf_literal_format_ok(void) {
  char buffer[16];
  return forward_fortified_vsnprintf(buffer, sizeof(buffer), "%d", 1);
}
