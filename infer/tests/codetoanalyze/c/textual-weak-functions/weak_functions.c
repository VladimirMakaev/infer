/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A function whose address the program takes or tests survives the Textual round trip with its
// prototype: the re-captured program reports what the native capture reports.

#include <stdlib.h>

void weak_hook(int fd, long expected, long next) __attribute__((__weak__));

int ext_callback(int* p, long n);

void register_callback(int (*cb)(int*, long));

// the weak function is called only when it is linked in: the test after the call names it again
void weak_tag(int fd, void* old_addr, void* new_addr) {
  if (weak_hook) {
    weak_hook(fd, (long)old_addr, (long)new_addr);
  }
}

void weak_tag_then_free_ok(int fd) {
  int* p = (int*)malloc(sizeof(int));
  weak_tag(fd, NULL, p);
  free(p);
}

void weak_tag_then_leak_bad(int fd) {
  int* p = (int*)malloc(sizeof(int));
  weak_tag(fd, NULL, p);
}

// a function that is only passed as a callback, never called by name
void register_ext_callback_then_leak_bad(void) {
  int* p = (int*)malloc(sizeof(int));
  register_callback(ext_callback);
}

void register_ext_callback_ok(void) { register_callback(ext_callback); }

// a leak that does not depend on any function address
void leak_bad(void) {
  int* p = (int*)malloc(sizeof(int));
  if (p != NULL) {
    *p = 0;
  }
}
