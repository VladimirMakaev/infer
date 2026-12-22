/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// An owner that frees its buffer through a deleter function stored in a
// function-pointer field, as C-style resource wrappers do. The call through
// the field is resolved to the function that was stored, so the free inside it
// is seen.

namespace function_pointer_deleter {

static void release_buf(char* p) { free(p); }

static void keep_buf(char*) {}

struct FnBuf {
  char* p;
  void (*d)(char*);
  FnBuf(char* q, void (*f)(char*)) : p(q), d(f) {}
  ~FnBuf() {
    if (d) {
      d(p);
    }
  }
};

// The constructor stores the deleter, the destructor calls it.
void local_function_pointer_dtor_ok() {
  FnBuf b((char*)malloc(8), &release_buf);
}

struct FnAggregate {
  char* p;
  void (*d)(char*);
  ~FnAggregate() {
    if (d) {
      d(p);
    }
  }
};

// As above, with the fields set by aggregate initialization.
void aggregate_function_pointer_dtor_ok() {
  FnAggregate b{(char*)malloc(8), &release_buf};
}

struct DirectBuf {
  char* p;
  explicit DirectBuf(char* q) : p(q) {}
  ~DirectBuf() { free(p); }
};

// The destructor frees the buffer directly.
void direct_dtor_ok() { DirectBuf b((char*)malloc(8)); }

// TRUE POSITIVE: the stored deleter frees nothing.
void noop_function_pointer_dtor_bad() { FnBuf b((char*)malloc(8), &keep_buf); }

// TRUE POSITIVE: nothing frees the buffer.
void leak_bad() {
  char* p = (char*)malloc(8);
  (void)p;
}

} // namespace function_pointer_deleter
