/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <stdlib.h>

// the C ABI entry point of the C++ demangler, as C code declares it, here with a declaration that
// requires the status
char* __cxa_demangle(const char* mangled_name,
                     char* output_buffer,
                     size_t* length,
                     int* status) __attribute__((nonnull(4)));

static const char mangled[] = "_ZN3foo3barEv";

char cxa_demangle_unchecked_bad() {
  int status = 0;
  char* name = __cxa_demangle(mangled, NULL, NULL, &status);
  char c = name[0];
  free(name);
  return c;
}

char cxa_demangle_checked_ok() {
  int status = 0;
  char* name = __cxa_demangle(mangled, NULL, NULL, &status);
  if (status != 0) {
    return 0;
  }
  char c = name[0];
  free(name);
  return c;
}

void cxa_demangle_leak_bad() {
  int status = 0;
  char* name = __cxa_demangle(mangled, NULL, NULL, &status);
  if (name != NULL) {
    name[0] = 'x';
  }
}

// the declaration's requirements hold with or without an output buffer
void cxa_demangle_null_status_bad() {
  char* name = __cxa_demangle(mangled, NULL, NULL, NULL);
  free(name);
}

void cxa_demangle_buffer_null_status_bad() {
  size_t length = 128;
  char* buffer = malloc(length);
  if (!buffer) {
    return;
  }
  char* name = __cxa_demangle(mangled, buffer, &length, NULL);
  free(name ? name : buffer);
}

// a call with a length stays an unknown call: here the length shares storage with the status,
// which the demangler writes last
union output_word {
  size_t length;
  int status;
};

int cxa_demangle_aliased_length_zero_bad() {
  union output_word word = {.length = 99};
  char* name = __cxa_demangle("_Z3foov", NULL, &word.length, &word.status);
  if (!name) {
    return 0;
  }
  free(name);
  if (word.length == 0) {
    return *(int*)0;
  }
  return 0;
}

void cxa_demangle_aliased_failure_bad() {
  union output_word word = {.length = 0};
  char* name = __cxa_demangle("!", NULL, &word.length, &word.status);
  free(name);
  if (word.length != 0) {
    int* p = NULL;
    *p = 1;
  }
}

void cxa_demangle_aliased_null_name_bad() {
  union output_word word = {.length = 0};
  char* name = __cxa_demangle(NULL, NULL, &word.length, &word.status);
  free(name);
  if (word.length != 0) {
    int* p = NULL;
    *p = 1;
  }
}
