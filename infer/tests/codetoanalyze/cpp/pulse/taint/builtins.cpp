/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// Taint sinks on C library functions that Infer also knows as builtins, such as
// malloc and free. See .inferconfig: the kinds Untrusted, MemoryApi, Validated.

namespace taint_builtins {

size_t untrusted_size();
void* untrusted_pointer();
size_t validated_size(size_t size);

void* malloc_untrusted_size_bad() { return malloc(untrusted_size()); }

void* std_malloc_untrusted_size_bad() { return std::malloc(untrusted_size()); }

void std_free_untrusted_pointer_bad() { std::free(untrusted_pointer()); }

void* malloc_validated_size_ok() {
  return malloc(validated_size(untrusted_size()));
}

// calloc is not a builtin: this was reported already
void* calloc_untrusted_size_bad() { return calloc(untrusted_size(), 1); }

} // namespace taint_builtins
