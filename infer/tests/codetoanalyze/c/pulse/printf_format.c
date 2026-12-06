/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The format argument of every printf-family function must not be null, and
// a function that forwards its own format argument must pass that requirement
// on to its callers.

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>

int printf_null_format_bad(void) { return printf(NULL); }

int printf_literal_format_ok(void) { return printf("%d\n", 1); }

void print_line(const char* format) { printf(format, 1); }

void print_line_null_format_bad(void) { print_line(NULL); }

void print_line_literal_format_ok(void) { print_line("%d\n"); }

void print_line_if_not_null(const char* format) {
  if (format != NULL) {
    printf(format, 1);
  }
}

void print_line_if_not_null_null_format_ok(void) {
  print_line_if_not_null(NULL);
}

int forward_vprintf(const char* format, ...) {
  va_list args;
  va_start(args, format);
  int result = vprintf(format, args);
  va_end(args);
  return result;
}

int vprintf_null_format_bad(void) { return forward_vprintf(NULL); }

int forward_vsprintf(char* buffer, const char* format, ...) {
  va_list args;
  va_start(args, format);
  int result = vsprintf(buffer, format, args);
  va_end(args);
  return result;
}

int vsprintf_null_format_bad(void) {
  char buffer[16];
  return forward_vsprintf(buffer, NULL);
}

int vsprintf_literal_format_ok(void) {
  char buffer[16];
  return forward_vsprintf(buffer, "%d", 1);
}

int forward_vsnprintf(char* buffer, size_t size, const char* format, ...) {
  va_list args;
  va_start(args, format);
  int result = vsnprintf(buffer, size, format, args);
  va_end(args);
  return result;
}

int vsnprintf_null_format_bad(void) {
  char buffer[16];
  return forward_vsnprintf(buffer, sizeof(buffer), NULL);
}

// a zero size allows a null buffer, not a null format
int vsnprintf_zero_size_null_format_bad(void) {
  return forward_vsnprintf(NULL, 0, NULL);
}

int vsnprintf_zero_size_literal_format_ok(void) {
  return forward_vsnprintf(NULL, 0, "%d", 1);
}

// a reader that builds a path from a format and its arguments
int read_first_char(const char* path_format, ...) {
  char path[64];
  va_list args;
  va_start(args, path_format);
  int length = vsnprintf(path, sizeof(path), path_format, args);
  va_end(args);
  return length < 0 ? -1 : path[0];
}

int read_first_char_null_format_bad(void) { return read_first_char(NULL, 3); }

int read_first_char_literal_format_ok(void) {
  return read_first_char("/tmp/%d", 3);
}

// a freed destination is reported before a null format, directly and through
// the functions that forward both
int vsprintf_freed_buffer_null_format_bad(int tag, ...) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  va_list args;
  va_start(args, tag);
  int result = vsprintf(buffer, NULL, args);
  va_end(args);
  return result;
}

int vsnprintf_freed_buffer_null_format_bad(int tag, ...) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  va_list args;
  va_start(args, tag);
  int result = vsnprintf(buffer, 16, NULL, args);
  va_end(args);
  return result;
}

int forward_vsprintf_freed_buffer_null_format_bad(void) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  return forward_vsprintf(buffer, NULL);
}

int forward_vsnprintf_freed_buffer_null_format_bad(void) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  return forward_vsnprintf(buffer, 16, NULL);
}

int forward_vsnprintf_freed_buffer_literal_format_bad(void) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  return forward_vsnprintf(buffer, 16, "%d", 1);
}

// and through two layers of such functions
int outer_vsprintf(char* buffer, const char* format) {
  return forward_vsprintf(buffer, format, 1);
}

int outer_vsnprintf(char* buffer, const char* format) {
  return forward_vsnprintf(buffer, 16, format, 1);
}

int nested_vsprintf_freed_buffer_null_format_bad(void) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  return outer_vsprintf(buffer, NULL);
}

int nested_vsnprintf_freed_buffer_null_format_bad(void) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  return outer_vsnprintf(buffer, NULL);
}

int nested_vsnprintf_null_format_bad(void) {
  char buffer[16];
  return outer_vsnprintf(buffer, NULL);
}

// with a zero size the destination is not used, so only the format is
int forward_vsnprintf_zero_size_freed_buffer_null_format_bad(void) {
  char* buffer = malloc(16);
  if (buffer == NULL) {
    return -1;
  }
  free(buffer);
  return forward_vsnprintf(buffer, 0, NULL);
}

// the models must not stop the analysis of what follows the call
void null_deref_after_printf_bad(void) {
  printf("%d\n", 1);
  int* p = NULL;
  *p = 0;
}

void null_deref_after_vsprintf_bad(void) {
  char buffer[16];
  forward_vsprintf(buffer, "%d", 1);
  int* p = NULL;
  *p = 0;
}
