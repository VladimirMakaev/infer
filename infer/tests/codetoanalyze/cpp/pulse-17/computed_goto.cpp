/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>

// the code a GNU computed goto jumps to keeps its exceptional edges, a computed
// goto in a constructor initializer reaches its label, label addresses that
// other code can read stay unknown, and a jump to a constant label destroys
// the variables it leaves the scope of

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

// a reference and what it is bound to are one variable: an address written
// through the reference is not a known number
int reference_write_keeps_address_unknown_bad() {
  int* p = nullptr;
  void* dest = &&done;
  void*& alias = dest;
  alias = &&other;
  if ((unsigned long)dest > 4096) {
    return *p;
  }
  goto* dest;
done:
  return 0;
other:
  return 1;
}

struct Resumable {
  void* resume;
  int steps;
};

void park_through_reference(Resumable* r, int now) {
  void*& slot = r->resume;
  slot = &&later;
  if (now) {
    goto* slot;
  }
  return;
later:
  r->steps++;
}

int caller_reads_label_parked_through_reference_bad() {
  int* p = nullptr;
  Resumable r{nullptr, 0};
  park_through_reference(&r, 0);
  if ((unsigned long)r.resume > 4096) {
    return *p;
  }
  return 0;
}

void park(Resumable* r, int now) {
  r->resume = &&later;
  if (now) {
    goto * r->resume;
  }
  return;
later:
  r->steps++;
}

int caller_reads_label_parked_bad() {
  int* p = nullptr;
  Resumable r{nullptr, 0};
  park(&r, 0);
  if ((unsigned long)r.resume > 4096) {
    return *p;
  }
  return 0;
}

// so is the variable of a range-for loop
int range_for_reference_write_keeps_address_unknown_bad() {
  int* p = nullptr;
  void* targets[] = {&&first, &&second};
  for (void*& target : targets) {
    target = &&second;
  }
  if ((unsigned long)targets[0] > 4096) {
    return *p;
  }
  goto* targets[0];
first:
  return 0;
second:
  return 1;
}

// a structured binding copies the table, which the AST shows only as the
// source of an opaque value
int structured_binding_copy_keeps_address_unknown_bad(int op) {
  static void* targets[] = {&&first, &&second};
  int* p = nullptr;
  auto [head, tail] = targets;
  if ((unsigned long)head > 4096 && tail != nullptr) {
    return *p;
  }
  goto* targets[op & 1];
first:
  return 0;
second:
  return 1;
}

struct NullOnExit {
  int** slot;
  ~NullOnExit() { *slot = nullptr; }
};

// [goto *__extension__ &&out] and [goto *_Generic(0, int: &&out)] are
// [goto out] for clang, which destroys [guard]
int extension_goto_runs_destructor_bad() {
  int x = 0;
  int* p = &x;
  {
    NullOnExit guard{&p};
    goto* __extension__&& out;
  }
out:
  return *p;
}

int generic_goto_runs_destructor_bad() {
  int x = 0;
  int* p = &x;
  {
    NullOnExit guard{&p};
    goto* _Generic(0, int: &&out);
  }
out:
  return *p;
}

int label_goto_runs_destructor_bad() {
  int x = 0;
  int* p = &x;
  {
    NullOnExit guard{&p};
    goto*&& out;
  }
out:
  return *p;
}

} // namespace computed_goto
