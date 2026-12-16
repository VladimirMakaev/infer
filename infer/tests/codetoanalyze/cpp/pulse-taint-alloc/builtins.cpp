/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// Taint sinks on malloc and free, which Infer also knows as builtins. See
// .inferconfig: the kinds Untrusted, MemoryApi, Validated.

namespace taint_builtins {

size_t untrusted_size();
void* untrusted_pointer();
size_t validated_size(size_t size);
void mark_pointer(int* p);

void* malloc_untrusted_size_bad() { return malloc(untrusted_size()); }

void* std_malloc_untrusted_size_bad() { return std::malloc(untrusted_size()); }

void std_free_untrusted_pointer_bad() { std::free(untrusted_pointer()); }

void* malloc_validated_size_ok() {
  return malloc(validated_size(untrusted_size()));
}

// calloc is not a builtin: this was reported already
void* calloc_untrusted_size_bad() { return calloc(untrusted_size(), 1); }

// delete calls Infer's builtin __delete, whose sink is ignored, also when
// another file declares a function of that name (declares_delete.cpp)
void synthetic_delete_ok() {
  int* p = new int;
  mark_pointer(p);
  delete p;
}

} // namespace taint_builtins
