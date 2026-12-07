/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Functions named like the C++ ABI demangler but with C++ linkage are other functions: their
// bodies decide what they do, not the model of abi::__cxa_demangle.

#include <cstdlib>

static char valid[] = "safe";
static const char mangled[] = "_Z3foov";

char* __cxa_demangle(const char*, char*, size_t*, int* status) {
  *status = 7;
  return valid;
}

namespace __cxxabiv1 {
char* __cxa_demangle(const char*, char*, size_t*, int* status) {
  *status = 7;
  return valid;
}
} // namespace __cxxabiv1

namespace cxa_demangle_lookalike {

int global_lookalike_bad() {
  int status = 0;
  char* result = ::__cxa_demangle(mangled, nullptr, nullptr, &status);
  if (status == 7) {
    return *static_cast<int*>(nullptr);
  }
  return result ? result[0] : 0;
}

int namespaced_lookalike_bad() {
  int status = 0;
  char* result =
      __cxxabiv1::__cxa_demangle(mangled, nullptr, nullptr, &status);
  if (status == 7) {
    return *static_cast<int*>(nullptr);
  }
  return result ? result[0] : 0;
}

int global_lookalike_ok() {
  int status = 0;
  return ::__cxa_demangle(mangled, nullptr, nullptr, &status)[0];
}

int namespaced_lookalike_ok() {
  int status = 0;
  return __cxxabiv1::__cxa_demangle(mangled, nullptr, nullptr, &status)[0];
}

} // namespace cxa_demangle_lookalike
