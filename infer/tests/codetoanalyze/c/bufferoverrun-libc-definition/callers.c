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

typedef unsigned char uint8_t;

void* calloc(size_t n, size_t size);
unsigned get_entry_size(void);

static uint8_t* find_entry(const char* name,
                           const uint8_t* start,
                           const uint8_t* end,
                           unsigned esize) {
  char* entry;
  unsigned len = strlen(name);
  unsigned i;
  char label[72] = {0};
  for (entry = (char*)(start + 56); entry < (char*)end; entry += esize) {
    for (i = 0; i < sizeof(label) / 2; i++)
      label[i] = entry[i * 2];
    label[i] = '\0';
    if (!strncmp(name, label, len)) {
      if (label[len] == 0 || !strcmp(&label[len], "bak"))
        return (uint8_t*)(entry - 56);
    }
  }
  return 0;
}

// Each name is a row of a local two-dimensional array: strncmp reads it within
// its 72 characters, the row count does not bound it.
static int find_all_entries(const uint8_t* start,
                            const uint8_t* end,
                            unsigned esize) {
  const char names[][72] = {
      "alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta"};
  unsigned i;
  int not_found = 1;
  for (i = 0; i < sizeof(names) / sizeof(names[0]); i++) {
    uint8_t* e = find_entry(names[i], start, end, esize);
    if (e == 0)
      continue;
    not_found = 0;
  }
  return not_found;
}

int find_entries_in_table_ok(void) {
  unsigned esize = get_entry_size();
  unsigned asize = get_entry_size() * esize;
  uint8_t* p = (uint8_t*)calloc(1, asize);
  if (p == 0)
    return -1;
  return find_all_entries(p, p + asize, esize);
}

struct entity {
  const char* pattern;
  int length;
};

// Every entry carries its own length, but the table is one abstract cell, so
// pattern and length are joins over all entries: each literal must still be
// checked against its own length, never against a longer entry's. p's contents
// come from an unknown call, so its length bounds nothing.
int match_entity_local_table_ok(void) {
  char p[16];
  fill_unknown(p);
  const struct entity entities[] = {
      {"quot", 4}, {"amp", 3}, {"apos", 4}, {"lt", 2}, {"gt", 2}};
  for (int i = 0; i < 5; ++i) {
    const struct entity entity = entities[i];
    if (strncmp(p + 1, entity.pattern, entity.length) == 0) {
      return i;
    }
  }
  return -1;
}

static const struct entity global_entities[] = {
    {"quot", 4}, {"amp", 3}, {"apos", 4}, {"lt", 2}, {"gt", 2}};

int match_entity_global_table_ok(void) {
  char p[16];
  fill_unknown(p);
  for (int i = 0; i < 5; ++i) {
    const struct entity entity = global_entities[i];
    if (strncmp(p + 1, entity.pattern, entity.length) == 0) {
      return i;
    }
  }
  return -1;
}

void index_out_of_bounds_bad(void) {
  char b[4];
  b[4] = 0;
}
