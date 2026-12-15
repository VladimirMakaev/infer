/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The header Infer force-includes during capture must not define a macro that the unit can see,
// such as diagnose_if: testing for it or providing a fallback must behave as with the compiler.
#if defined(diagnose_if)
constexpr bool diagnose_if_is_a_macro = true;
#else
constexpr bool diagnose_if_is_a_macro = false;
#endif

#ifndef diagnose_if
#define diagnose_if(...) __attribute__((__diagnose_if__(__VA_ARGS__)))
#endif

namespace capture_header_macros {
diagnose_if(false, "unused", "warning") int annotated_through_fallback();

void macro_undefined_branch_bad() {
  if (!diagnose_if_is_a_macro) {
    int* p = nullptr;
    *p = 1;
  }
}

void macro_defined_branch_ok() {
  if (diagnose_if_is_a_macro) {
    int* p = nullptr;
    *p = 1;
  }
}
} // namespace capture_header_macros
