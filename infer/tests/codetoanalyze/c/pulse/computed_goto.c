/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// a GNU computed goto jumps to a label whose address is taken: the code after
// such a label is analyzed, with the label taken tied to the selecting value

int computed_goto_reaches_target_bad(void) {
  static void* targets[] = {&&skip, &&deref};
  int* p = NULL;
  goto* targets[1];
skip:
  return 0;
deref:
  return *p;
}

int computed_goto_reaches_target_ok(int op) {
  static void* targets[] = {&&deref, &&skip};
  int x = 0;
  int* p = &x;
  goto* targets[op & 1];
skip:
  return 0;
deref:
  return *p;
}

// the entry the argument selects dereferences null
int computed_goto_index_reaches_target_bad(int op) {
  static void* targets[] = {&&deref, &&skip};
  int* p = NULL;
  goto* targets[op & 1];
skip:
  return 0;
deref:
  return *p;
}

int computed_goto_interpreter_ok(const unsigned char* pc) {
  static void* ops[] = {&&op_inc, &&op_halt};
  int acc = 0;
  goto* ops[*pc++];
op_inc:
  acc++;
  goto* ops[*pc++];
op_halt:
  return acc;
}

// a pointer only ever set to [&&done] jumps to [done] alone
int computed_goto_single_target_ok(int take_direct) {
  void* dest = &&done;
  (void)&&deref;
  int value = 1;
  int* p = &value;
  if (take_direct) {
    goto deref;
  }
  p = NULL;
  goto* dest;
done:
  return 0;
deref:
  return *p;
}

// a constant index selects one entry of the table
int computed_goto_constant_index_ok(int read) {
  static void* targets[] = {&&done, &&deref};
  int value = 1;
  int* p;
  if (read) {
    p = &value;
    goto* targets[1];
  }
  p = NULL;
  goto* targets[0];
done:
  return 0;
deref:
  return *p;
}

// the entry taken is the one the index selects
int computed_goto_index_selects_entry_ok(int read) {
  static void* targets[] = {&&done, &&deref};
  int value = 1;
  int* p = &value;
  int index = 1;
  if (!read) {
    p = NULL;
    index = 0;
  }
  goto* targets[index];
done:
  return 0;
deref:
  return *p;
}

// the label taken is the one the pointer holds
int computed_goto_value_selects_label_ok(int read) {
  int value = 1;
  int* p = &value;
  void* next = &&deref;
  if (!read) {
    p = NULL;
    next = &&done;
  }
  goto* next;
done:
  return 0;
deref:
  return *p;
}

// the label the argument selects dereferences null
int computed_goto_value_selects_label_bad(int read) {
  int* p = NULL;
  void* next = read ? &&deref : &&done;
  goto* next;
done:
  return 0;
deref:
  return *p;
}

// a label whose address is only an operand of [sizeof] is not a target
int computed_goto_unevaluated_label_ok(void) {
  int* p = NULL;
  void* dest = &&done;
  (void)sizeof(&&deref);
  goto* dest;
done:
  return 0;
deref:
  return *p;
}

// [sizeof] evaluates the size of a variable length array: the assignment in it
// changes the target
int computed_goto_vla_size_sets_target_bad(void) {
  int* p = NULL;
  int n = 3;
  void* dest = &&done;
  unsigned long size = sizeof(int[((dest = &&deref), n)]);
  goto* dest;
done:
  return size == 0;
deref:
  return *p;
}

// [__builtin_choose_expr] only evaluates the arm its constant selects
int computed_goto_choose_expr_ok(void) {
  int* p = NULL;
  void* dest = __builtin_choose_expr(1, &&done, &&deref);
  goto* dest;
done:
  return 0;
deref:
  return *p;
}

int computed_goto_choose_expr_bad(void) {
  int* p = NULL;
  void* dest = __builtin_choose_expr(0, &&done, &&deref);
  goto* dest;
done:
  return 0;
deref:
  return *p;
}

// the address of a label is not a known number: a test on its value can go
// either way
int label_address_compared_bad(void) {
  int* p = NULL;
  if ((unsigned long)&&done > 4096) {
    return *p;
  }
done:
  return 0;
}

// so is a pointer that holds it, when code other than a computed goto reads it
int label_address_variable_compared_bad(void) {
  int* p = NULL;
  void* dest = &&done;
  if ((unsigned long)dest > 4096) {
    return *p;
  }
  goto* dest;
done:
  return 0;
}
