/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A C-linkage __cxa_demangle whose body is part of the analysis is analysed, not modelled. Every
// C-linkage declaration of it names this one function, whatever its namespace, so this definition
// lives apart from the modelled calls of cpp/pulse/cxa_demangle.cpp.

#include <cstdlib>

extern "C" char* __cxa_demangle(const char*, char*, size_t*, int* status) {
  if (status) {
    *status = -2;
  }
  return nullptr;
}

namespace cxa_demangle_captured {

static const char invalid_mangled[] = "!";

int captured_invalid_name_bad() {
  char* result = __cxa_demangle(invalid_mangled, nullptr, nullptr, nullptr);
  if (!result) {
    return *static_cast<int*>(nullptr);
  }
  free(result);
  return 0;
}

int captured_invalid_name_ok() {
  char* result = __cxa_demangle(invalid_mangled, nullptr, nullptr, nullptr);
  if (result) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace cxa_demangle_captured
