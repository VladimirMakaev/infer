/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>

// the code a GNU computed goto jumps to keeps its exceptional edges, and a
// computed goto in a constructor initializer reaches its label

namespace computed_goto {

int value_after_computed_goto_caught_ok() {
  std::optional<int> maybe;
  try {
    void* dest = &&target;
    goto* dest;
  target:
    return maybe.value();
  } catch (const std::bad_optional_access&) {
    return 0;
  }
}

int value_after_computed_goto_caught_bad() {
  std::optional<int> maybe;
  try {
    void* dest = &&target;
    goto* dest;
  target:
    (void)maybe.value();
  } catch (const std::bad_optional_access&) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct InitializerJumpOk {
  int value;
  InitializerJumpOk()
      : value(({
          void* dest = &&ready;
          goto* dest;
        ready:
          42;
        })) {}
};

int initializer_jump_ok() { return InitializerJumpOk().value; }

struct InitializerJumpBad {
  int value;
  InitializerJumpBad()
      : value(({
          void* dest = &&ready;
          int* p = nullptr;
          goto* dest;
        ready:
          *p;
        })) {}
};

int initializer_jump_bad() { return InitializerJumpBad().value; }

} // namespace computed_goto
