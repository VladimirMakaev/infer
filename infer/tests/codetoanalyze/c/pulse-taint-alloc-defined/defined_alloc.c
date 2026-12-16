/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// A program that defines its own malloc and free (built with -ffreestanding
// -fno-builtin): the sinks configured on malloc and free are meant for the C
// library functions, so calls to these definitions are not checked. See
// .infertaintconfig and c/pulse-taint-alloc for the library functions.

size_t untrusted_size(void);
void* untrusted_pointer(void);
void transmit_size(size_t size);

static unsigned char buffer[32];

void* malloc(size_t ignored) { return buffer; }

void free(void* ignored) {}

void* defined_malloc_untrusted_size_ok(void) {
  return malloc(untrusted_size());
}

void defined_free_untrusted_pointer_ok(void) { free(untrusted_pointer()); }

// the other configured sinks are checked as before
void transmit_untrusted_size_bad(void) { transmit_size(untrusted_size()); }
