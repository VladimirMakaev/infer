/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace parameter_object_calling_convention {

#if __cplusplus >= 201703L
using Address = __UINTPTR_TYPE__;

// Neither copyable nor movable, so a prvalue argument of this type is the
// parameter object under the ordinary calling convention. With regcall, Clang
// passes it in registers anyway, and the callee rebuilds it in a parameter
// object of its own, at another address.
struct Located {
  Address constructed_at;
  Located() : constructed_at(reinterpret_cast<Address>(this)) {}
  Located(const Located&) = delete;
  Located(Located&&) = delete;
};

__attribute__((regcall)) bool moved_on_entry_regcall(Located value) {
  return value.constructed_at != reinterpret_cast<Address>(&value);
}

bool moved_on_entry(Located value) {
  return value.constructed_at != reinterpret_cast<Address>(&value);
}

// The parameter is rebuilt elsewhere on entry, so the dereference is reachable.
int TP_regcall_conditional_argument_bad(bool c) {
  if (moved_on_entry_regcall(c ? Located() : Located())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_regcall_argument_bad() {
  if (moved_on_entry_regcall(Located())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The selected operand constructs the parameter object itself: the dereference
// is unreachable.
int FP_conditional_argument_ok(bool c) {
  if (moved_on_entry(c ? Located() : Located())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int argument_ok() {
  if (moved_on_entry(Located())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

} // namespace parameter_object_calling_convention
