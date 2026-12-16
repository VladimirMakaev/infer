/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// strcmp and strncmp are defined in libc_definitions.c, in the same capture:
// the calls below must use the models, which read each argument only up to the
// first difference or null character.

typedef unsigned long size_t;

int strcmp(const char* s1, const char* s2);
int strncmp(const char* s1, const char* s2, size_t n);
int strcasecmp(const char* s1, const char* s2);
size_t strlen(const char* s);
void fill_unknown(char* buf);

int strcmp_literals_ok(void) { return strcmp("user", "userdebug") == 0; }

int strcmp_parameter_and_literal_ok(const char* build_type) {
  return strcmp(build_type, "user") == 0;
}

int strcmp_terminated_buffer_ok(void) {
  char buf[64];
  buf[0] = 0;
  return strcmp(buf, "debug") == 0;
}

int strcasecmp_literals_ok(void) { return strcasecmp("User", "user") == 0; }

// n is symbolic in the wrapper: an empty prefix makes it 0 at the call site,
// so strncmp reads nothing (no index -1).
int starts_with(const char* s, const char* prefix) {
  return strncmp(s, prefix, strlen(prefix)) == 0;
}

int starts_with_empty_prefix_ok(void) { return starts_with("abc", ""); }

// The same wrapper with n = strlen("abcde") = 5 on a 4-character buffer without
// a null character: strncmp reads b[4], past its end.
int starts_with_unterminated_too_short_bad(void) {
  char b[4];
  b[0] = 'a';
  b[1] = 'b';
  b[2] = 'c';
  b[3] = 'd';
  return starts_with(b, "abcde");
}

int strncmp_unterminated_within_n_ok(void) {
  char b[4];
  b[0] = 'a';
  b[1] = 'b';
  b[2] = 'c';
  b[3] = 'd';
  return strncmp(b, "abcdx", 4) == 0;
}

// The contents come from an unknown call, so where the null character is, is
// unknown: the model assumes the string is terminated within its buffer.
int strcmp_contents_from_unknown_call_ok(void) {
  char b[4];
  fill_unknown(b);
  return strcmp(b, "abcdefgh") == 0;
}

// b holds four characters and no null character: comparing it with a longer
// string reads b[4], past its end.
int strcmp_unterminated_too_short_bad(void) {
  char b[4] = {'a', 'b', 'c', 'd'};
  return strcmp(b, "abcdx") == 0;
}

int strcmp_unterminated_stores_too_short_bad(void) {
  char b[4];
  b[0] = 'a';
  b[1] = 'b';
  b[2] = 'c';
  b[3] = 'd';
  return strcmp(b, "abcdx") == 0;
}

int strncmp_unterminated_n_too_big_bad(void) {
  char b[4];
  b[0] = 'a';
  b[1] = 'b';
  b[2] = 'c';
  b[3] = 'd';
  return strncmp(b, "abcdx", 5) == 0;
}

void index_out_of_bounds_bad(void) {
  char b[4];
  b[4] = 0;
}
