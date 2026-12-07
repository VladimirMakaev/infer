/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// abi::__cxa_demangle(mangled_name, nullptr, nullptr, status) returns a new malloc'ed buffer with
// *status = 0, or NULL with *status = -1 (out of memory), -2 (invalid name) or -3 (NULL name).
// Calls with an output buffer or a length, and calls on a literal name, stay unknown calls.

#include <cstdlib>
#include <memory>

// as the C++ ABI runtime declares it
namespace __cxxabiv1 {
extern "C" char* __cxa_demangle(const char* mangled_name,
                                char* output_buffer,
                                size_t* length,
                                int* status);
} // namespace __cxxabiv1
namespace abi = __cxxabiv1;

namespace cxa_demangle {

static const char mangled[] = "_ZN3foo3barEv"; // foo::bar()
static const char invalid_mangled[] = "!";

// ------------------------------ result ------------------------------

char unchecked_result_bad() {
  int status = 0;
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &status);
  char c = name[0];
  free(name);
  return c;
}

char checked_result_ok() {
  int status = 0;
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &status);
  if (name == nullptr) {
    return 0;
  }
  char c = name[0];
  free(name);
  return c;
}

char checked_status_ok() {
  int status = -1;
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &status);
  if (status != 0) {
    return 0;
  }
  char c = name[0];
  free(name);
  return c;
}

// the status is optional
char null_status_unchecked_result_bad() {
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, nullptr);
  char c = name[0];
  free(name);
  return c;
}

char null_status_checked_result_ok() {
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, nullptr);
  if (name == nullptr) {
    return 0;
  }
  char c = name[0];
  free(name);
  return c;
}

// the mangled name comes from the caller and may be NULL
char param_checked_result_ok(const char* name_from_caller) {
  int status = 0;
  char* name = abi::__cxa_demangle(name_from_caller, nullptr, nullptr, &status);
  if (status != 0) {
    return 0;
  }
  char c = name[0];
  free(name);
  return c;
}

// ------------------------------ status ------------------------------

void invalid_name_status_bad() {
  int status = 0;
  char* name = abi::__cxa_demangle(invalid_mangled, nullptr, nullptr, &status);
  if (status == -2) {
    int* p = nullptr;
    *p = 42;
  }
  free(name);
}

// valid arguments never give -3, and a NULL result comes with a non-zero status
void invalid_arguments_status_with_valid_arguments_ok() {
  int status = 0;
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &status);
  if (status == -3 || (status == 0 && name == nullptr) ||
      (status != 0 && name != nullptr)) {
    int* p = nullptr;
    *p = 42;
  }
  free(name);
}

// the failure statuses for a non-NULL name are -1 and -2
int failure_status_is_discrete_ok(const char* name_from_caller) {
  if (!name_from_caller) {
    return 0;
  }
  int status = 99;
  char* name = abi::__cxa_demangle(name_from_caller, nullptr, nullptr, &status);
  if (!name && status != -1 && status != -2) {
    return *static_cast<int*>(nullptr);
  }
  free(name);
  return 0;
}

void null_mangled_name_status_bad() {
  int status = 0;
  char* name = abi::__cxa_demangle(nullptr, nullptr, nullptr, &status);
  if (status == -3) {
    int* p = nullptr;
    *p = 42;
  }
  free(name);
}

// the address of a field is not NULL
struct outputs {
  size_t length;
  int status;
};

char field_outputs_ok() {
  outputs out = {0, -1};
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &out.status);
  if (out.status != 0) {
    return 0;
  }
  char c = name[0];
  free(name);
  return c;
}

struct symbol {
  char name[16];
};

int field_name_ok(symbol* sym) {
  int status;
  char* name = abi::__cxa_demangle(sym->name, nullptr, nullptr, &status);
  free(name);
  return sym->name[0];
}

// ------------------------------ ownership ------------------------------

void result_leaked_bad() {
  int status = 0;
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &status);
  if (name != nullptr) {
    name[0] = 'x';
  }
}

void result_owned_by_unique_ptr_ok() {
  int status = 0;
  std::unique_ptr<char, void (*)(void*)> name(
      abi::__cxa_demangle(mangled, nullptr, nullptr, &status), std::free);
}

// true positive with or without the model: [free] invalidates whatever it is given
char use_after_free_bad() {
  int status = 0;
  char* name = abi::__cxa_demangle(mangled, nullptr, nullptr, &status);
  free(name);
  return name[0];
}

// --------------------------- unknown calls ---------------------------

// a literal name stays an unknown call: telling a valid one from a malformed one needs a demangler
void invalid_literal_ignored_ok() {
  abi::__cxa_demangle("!", nullptr, nullptr, nullptr);
}

void truncated_encoding_ignored_ok() {
  abi::__cxa_demangle("_Z", nullptr, nullptr, nullptr);
}

void global_prefix_ignored_ok() {
  abi::__cxa_demangle("_GLOBAL__", nullptr, nullptr, nullptr);
}

void plain_identifier_ignored_ok() {
  abi::__cxa_demangle("plain_identifier", nullptr, nullptr, nullptr);
}

// FN: the leak of a valid literal's result is missed
void FN_valid_literal_ignored_bad() {
  abi::__cxa_demangle("_Z3foov", nullptr, nullptr, nullptr);
}

// FN: a call with a length stays an unknown call
void FN_length_result_ignored_bad() {
  size_t length = 0;
  int status = 0;
  abi::__cxa_demangle(mangled, nullptr, &length, &status);
}

// a call with an output buffer stays an unknown call; true positive with or without the model
int in_place_overwrites_first_byte_bad() {
  size_t length = 128;
  char* buffer = (char*)malloc(length);
  if (!buffer) {
    return 0;
  }
  *buffer = 0;
  char* result = abi::__cxa_demangle(mangled, buffer, &length, nullptr);
  if (!result) {
    free(buffer);
    return 0;
  }
  if (result == buffer && *buffer != 0) {
    return *static_cast<int*>(nullptr);
  }
  free(result);
  return 0;
}

char buffer_reused_in_place_bad(size_t size) {
  int status = 0;
  size_t length = size;
  char* buffer = (char*)malloc(size);
  if (buffer == nullptr) {
    return 0;
  }
  char* name = abi::__cxa_demangle(mangled, buffer, &length, &status);
  if (name == buffer) {
    free(name);
    return buffer[0];
  }
  if (name == nullptr) {
    free(buffer);
  } else {
    free(name);
  }
  return 0;
}

int spare_buffer_reuse_ok() {
  size_t length = 128;
  char* buffer = (char*)malloc(length);
  if (!buffer) {
    return 0;
  }
  char* result = abi::__cxa_demangle(mangled, buffer, &length, nullptr);
  if (!result) {
    free(buffer);
    return 0;
  }
  char c = buffer[0];
  free(result);
  return c;
}

} // namespace cxa_demangle
