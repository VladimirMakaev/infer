/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A stand-in for the fortified declarations of bionic, Android's C library:
// with _FORTIFY_SOURCE, its vsnprintf and vsprintf are static overloadable
// wrappers defined in bits/fortify/stdio.h, which add the size of the
// destination and call the checking builtins.

#include <stdarg.h>
#include <stddef.h>

static __inline__ __attribute__((overloadable)) int vsnprintf(
    char* const __attribute__((pass_object_size(1))) dest,
    size_t size,
    const char* format,
    va_list ap) {
  return __builtin___vsnprintf_chk(
      dest, size, 0, __builtin_object_size(dest, 1), format, ap);
}

static __inline__ __attribute__((overloadable)) int vsprintf(
    char* const __attribute__((pass_object_size(1))) dest,
    const char* format,
    va_list ap) {
  return __builtin___vsprintf_chk(
      dest, 0, __builtin_object_size(dest, 1), format, ap);
}
