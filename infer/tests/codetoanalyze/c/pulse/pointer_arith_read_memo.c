/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// a byte read through pointer arithmetic in a callee, checked by the caller and read again

static int g;

int* byte_flag_get(const unsigned char* p) { return *(p + 4) ? &g : NULL; }

const unsigned char* byte_flag_source(void);
const unsigned char* byte_flag_other_source(void);
void byte_flag_scribble(unsigned char* p);
void byte_flag_observe(const unsigned char* p);
unsigned char* byte_flag_mutable_source(void);
void byte_flag_fill(unsigned char* p);
void* memset(void* s, int c, size_t n);
void bzero(void* s, size_t n);

struct byte_flag_blob {
  unsigned char data[16];
};

struct byte_flag_blob byte_flag_load(void);
struct byte_flag_blob* byte_flag_load_ptr(void);

int byte_flag_checked_twice_ok(void) {
  const unsigned char* p = byte_flag_source();
  if (byte_flag_get(p)) {
    return *byte_flag_get(p);
  }
  return 0;
}

int byte_flag_unchecked_bad(const unsigned char* p) { return *byte_flag_get(p); }

int byte_flag_other_buffer_bad(void) {
  const unsigned char* p = byte_flag_source();
  const unsigned char* q = byte_flag_other_source();
  if (byte_flag_get(p)) {
    return *byte_flag_get(q);
  }
  return 0;
}

int byte_flag_rewritten_between_bad(void) {
  unsigned char* p = byte_flag_mutable_source();
  if (byte_flag_get(p)) {
    byte_flag_scribble(p);
    return *byte_flag_get(p);
  }
  return 0;
}

// a pointer to const does not stop an unknown callee from writing through a cast
int byte_flag_observed_between_bad(void) {
  const unsigned char* p = byte_flag_source();
  if (byte_flag_get(p)) {
    byte_flag_observe(p);
    return *byte_flag_get(p);
  }
  return 0;
}

// a fill whose size is the size of the object writes all of its bytes, also of an array
int byte_flag_local_array_memset_bad(void) {
  unsigned char buf[64];
  byte_flag_fill(buf);
  if (byte_flag_get(buf)) {
    memset(buf, 0, sizeof(buf));
    return *byte_flag_get(buf);
  }
  return 0;
}

int byte_flag_local_array_bzero_bad(void) {
  unsigned char buf[64];
  byte_flag_fill(buf);
  if (byte_flag_get(buf)) {
    bzero(buf, sizeof(buf));
    return *byte_flag_get(buf);
  }
  return 0;
}

int byte_flag_local_struct_memset_bad(void) {
  struct byte_flag_blob x = byte_flag_load();
  if (byte_flag_get(x.data)) {
    memset(&x, 0, sizeof(x));
    return *byte_flag_get(x.data);
  }
  return 0;
}

int byte_flag_heap_struct_memset_bad(void) {
  struct byte_flag_blob* p = byte_flag_load_ptr();
  if (byte_flag_get(p->data)) {
    memset(p, 0, sizeof(*p));
    return *byte_flag_get(p->data);
  }
  return 0;
}

// a modelled call may write through any argument that points to non-const memory

int snprintf(char* s, size_t n, const char* format, ...);

int byte_flag_local_snprintf_bad(void) {
  unsigned char buf[16];
  byte_flag_fill(buf);
  if (byte_flag_get(buf)) {
    snprintf((char*)buf, sizeof(buf), "abcd");
    return *byte_flag_get(buf);
  }
  return 0;
}

int byte_flag_param_snprintf_bad(unsigned char* buf) {
  if (byte_flag_get(buf)) {
    snprintf((char*)buf, 16, "abcd");
    return *byte_flag_get(buf);
  }
  return 0;
}

// two results of an unknown function are only assumed to be the same pointer, also when they come
// from a callee or once their arguments are found equal: bytes read through them need not agree

const unsigned char* byte_flag_wrap_ret(void) { return byte_flag_source(); }

void byte_flag_wrap_out(const unsigned char** out) { *out = byte_flag_source(); }

struct byte_flag_holder {
  const unsigned char* data;
};

struct byte_flag_holder byte_flag_wrap_holder(void) {
  struct byte_flag_holder h = {byte_flag_source()};
  return h;
}

struct byte_flag_holder* byte_flag_holder_source(void);
const unsigned char* byte_flag_keyed_source(int key);

int byte_flag_two_wrapped_results_bad(void) {
  const unsigned char* a = byte_flag_wrap_ret();
  const unsigned char* b = byte_flag_wrap_ret();
  if (byte_flag_get(a)) {
    return *byte_flag_get(b);
  }
  return 0;
}

int byte_flag_two_out_param_results_bad(void) {
  const unsigned char* a;
  const unsigned char* b;
  byte_flag_wrap_out(&a);
  byte_flag_wrap_out(&b);
  if (byte_flag_get(a)) {
    return *byte_flag_get(b);
  }
  return 0;
}

int byte_flag_two_returned_fields_bad(void) {
  struct byte_flag_holder a = byte_flag_wrap_holder();
  struct byte_flag_holder b = byte_flag_wrap_holder();
  if (byte_flag_get(a.data)) {
    return *byte_flag_get(b.data);
  }
  return 0;
}

int byte_flag_pointer_field_of_two_results_bad(void) {
  struct byte_flag_holder* a = byte_flag_holder_source();
  struct byte_flag_holder* b = byte_flag_holder_source();
  if (byte_flag_get(a->data)) {
    return *byte_flag_get(b->data);
  }
  return 0;
}

int byte_flag_keys_found_equal_bad(int x, int y) {
  const unsigned char* a = byte_flag_keyed_source(x);
  const unsigned char* b = byte_flag_keyed_source(y);
  if (byte_flag_get(a)) {
    if (x == y) {
      return *byte_flag_get(b);
    }
  }
  return 0;
}

// one result, read twice
int byte_flag_one_wrapped_result_ok(void) {
  const unsigned char* a = byte_flag_wrap_ret();
  if (byte_flag_get(a)) {
    return *byte_flag_get(a);
  }
  return 0;
}
