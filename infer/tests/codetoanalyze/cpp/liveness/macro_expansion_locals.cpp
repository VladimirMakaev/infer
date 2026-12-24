/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. Locals are told apart by the location of their
// declaration, and every declaration inside one macro expansion has the
// location of the expansion. When the macro is expanded inside its own
// argument, the `inner` and `saved` of the outer and of the nested block
// become one variable each, so the nested store hides the outer one and the
// outer store is reported dead. The FP_ row disappears when same-named locals
// of one expansion stay distinct; the _bad control, an expansion that never
// restores the saved pointer, must keep reporting.

#define SAVE_AND_RESTORE(BODY) \
  {                            \
    bool inner = false;        \
    bool* saved = flag;        \
    flag = &inner;             \
    BODY;                      \
    flag = saved;              \
  }

#define SAVE_AND_DROP(BODY) \
  {                         \
    bool inner = false;     \
    bool* saved = flag;     \
    flag = &inner;          \
    BODY;                   \
  }

namespace macro_expansion_locals {

bool FP_nested_expansion_restores_ok(bool* flag) {
  SAVE_AND_RESTORE(SAVE_AND_RESTORE(*flag = true));
  return *flag;
}

bool separate_expansions_restore_ok(bool* flag) {
  SAVE_AND_RESTORE(*flag = true);
  SAVE_AND_RESTORE(*flag = false);
  return *flag;
}

bool expansion_never_restores_bad(bool* flag) {
  SAVE_AND_DROP(*flag = true);
  return true;
}

} // namespace macro_expansion_locals
