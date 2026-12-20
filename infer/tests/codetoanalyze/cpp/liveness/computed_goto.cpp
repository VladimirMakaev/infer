/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// GNU computed goto (labels as values). `goto *e` may jump to any label whose
// address may be in `e`, so a store read only after such a label is live. Both
// interpreters read bytes until one has its low bit set, so pc must point to
// readable bytes holding such a byte.
namespace computed_goto {

// [bb_start] is read at [charge]
long computed_live_ok(const unsigned char* pc) {
  static void* const handlers[] = {&&again, &&charge};
  const unsigned char* bb_start = pc;
  goto* handlers[*pc++ & 1u];
again:
  bb_start = pc;
  goto* handlers[*pc++ & 1u];
charge:
  return pc - bb_start;
}

long direct_live_ok(const unsigned char* pc) {
  const unsigned char* bb_start = pc;
  if (*pc++ & 1u) {
    goto charge;
  }
again:
  bb_start = pc;
  if (*pc++ & 1u) {
    goto charge;
  }
  goto again;
charge:
  return pc - bb_start;
}

int dead_control_bad(int x) {
  int marker = x + 1;
  marker = x - 1;
  return marker;
}

int store_read_at_target_ok(int op) {
  static void* targets[] = {&&read_x, &&skip};
  int x = op * 2; // read at [read_x], reached only by the computed goto
  goto* targets[op & 1];
skip:
  return 0;
read_x:
  return x;
}

int store_read_at_target_through_variable_ok(int op) {
  void* next = op ? &&read_x : &&skip;
  int x = op + 1;
  goto* next;
skip:
  return 0;
read_x:
  return x;
}

void* saved_target;
void* next_target;
void restore_target(); // may copy [saved_target] into [next_target]

// other code can write a global: it may hold any label address
int store_read_at_target_through_global_ok(int op) {
  saved_target = &&read_x;
  int x = op + 1;
  next_target = &&skip;
  restore_target();
  goto* next_target;
skip:
  return 0;
read_x:
  return x;
}

int store_read_at_target_through_extern_ok(int op) {
  extern void* next_target;
  saved_target = &&read_x;
  int x = op + 1;
  next_target = &&skip;
  restore_target();
  goto* next_target;
skip:
  return 0;
read_x:
  return x;
}

// a lambda can write a static local without capturing it
int store_read_at_target_after_lambda_write_ok(int op) {
  static void* targets[] = {&&skip, &&read_x};
  auto select_read = [] { targets[0] = targets[1]; };
  int x = op + 1;
  select_read();
  goto* targets[0];
skip:
  return 0;
read_x:
  return x;
}

// so can a member function of a local class
int store_read_at_target_after_local_class_write_ok(int op) {
  static void* targets[] = {&&skip, &&read_x};
  struct Select {
    static void read() { targets[0] = targets[1]; }
  };
  int x = op + 1;
  Select::read();
  goto* targets[0];
skip:
  return 0;
read_x:
  return x;
}

int interpreter_loop_ok(const unsigned char* pc) {
  static void* ops[] = {&&op_inc, &&op_dec, &&op_halt};
  int acc = 0;
  goto* ops[*pc++];
op_inc:
  acc++;
  goto* ops[*pc++];
op_dec:
  acc--;
  goto* ops[*pc++]; // the increment of [pc] is read at [op_inc]
op_halt:
  return acc;
}

int store_overwritten_at_every_target_bad(int op) {
  static void* targets[] = {&&first, &&second};
  int x = op; // every target writes [x] before reading it
  goto* targets[op & 1];
first:
  x = 1;
  return x;
second:
  x = 2;
  return x;
}

// [goto *&&l] is a plain [goto l]: it cannot reach the other labels
int constant_target_bad(int c) {
  static void* targets[] = {&&read_x};
  int x = c;
  goto*&& done;
read_x:
  return x;
done:
  return 0;
}

// [dest] only ever holds [&&done], so the computed goto cannot read [x] at
// [use]: the second write to [x] is dead
int store_dead_before_single_target_bad(int n, int read) {
  void* dest = &&done;
  int x = n;
  if (read) {
    goto use;
  }
  x = n ^ 3;
  (void)&&use;
  goto* dest;
done:
  return 0;
use:
  return x;
}

// clang evaluates the size of a variable length array behind a pointer, which
// is not in the AST: it may change the target, so [x] is read at [read_x]
int store_read_at_target_set_in_vla_size_ok(int n) {
  void* dest = &&skip;
  int x = n + 9;
  int (*rows)[((dest = &&read_x), n)] = nullptr;
  goto* dest;
read_x:
  return x;
skip:
  return rows == nullptr;
}

// without an indirect goto, a label reached by no goto stays unreachable
void* label_address_without_indirect_goto_bad(long c) {
  long x = c;
  if (c > 0) {
    return &&unused;
  }
  return nullptr;
unused:
  return reinterpret_cast<void*>(x);
}

} // namespace computed_goto
