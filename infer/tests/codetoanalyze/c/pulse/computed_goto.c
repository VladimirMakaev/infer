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

// clang also evaluates the size of a variable length array in a type written
// behind a pointer, in a cast, a typedef or [__typeof__], although that size is
// not in the AST: the assignment in it changes the target
int computed_goto_vla_pointer_sets_target_bad(int n) {
  int* p = NULL;
  void* dest = &&done;
  int (*rows)[((dest = &&deref), n)] = NULL;
  goto* dest;
done:
  return rows == NULL;
deref:
  return *p;
}

int computed_goto_vla_cast_sets_target_bad(int n) {
  int* p = NULL;
  void* dest = &&done;
  (void)(int (*)[((dest = &&deref), n)]) NULL;
  goto* dest;
done:
  return 0;
deref:
  return *p;
}

int computed_goto_vla_typedef_sets_target_bad(int n) {
  int* p = NULL;
  void* dest = &&done;
  typedef int (*Rows)[((dest = &&deref), n)];
  Rows rows = NULL;
  goto* dest;
done:
  return rows == NULL;
deref:
  return *p;
}

int computed_goto_vla_typeof_sets_target_bad(int n) {
  int* p = NULL;
  void* dest = &&done;
  __typeof__(int[((dest = &&deref), n)])* rows = NULL;
  goto* dest;
done:
  return rows == NULL;
deref:
  return *p;
}

// so is the operand of [__typeof__] when its type has such a size
int computed_goto_typeof_operand_sets_target_bad(int n) {
  int* p = NULL;
  int row[n];
  void* dest = &&done;
  __typeof__(*((dest = &&deref), &row))* rows = NULL;
  goto* dest;
done:
  return rows == NULL;
deref:
  return *p;
}

// and that code can take the address of a label that no other code takes
int computed_goto_label_address_in_vla_size_bad(int n,
                                                void** slot,
                                                int direct) {
  int* p = NULL;
  (void)&&done;
  if (direct) {
    goto done;
  }
  (void)(int (*)[((*slot = &&deref), n)]) NULL;
  goto** slot;
done:
  return 0;
deref:
  return *p;
}

static void* last_target;

static void record_target(void** target) { last_target = *target; }

// the cleanup function of a variable receives its address and reads it
int computed_goto_cleanup_records_target_bad(void) {
  int* p = NULL;
  {
    void* dest __attribute__((cleanup(record_target))) = &&done;
    goto* dest;
  done:;
  }
  if ((unsigned long)last_target > 4096) {
    return *p;
  }
  return 0;
}

// the same cleanup without a computed goto
int cleanup_records_label_address_bad(void) {
  int* p = NULL;
  {
    void* dest __attribute__((cleanup(record_target))) = &&done;
    (void)dest;
  done:;
  }
  if ((unsigned long)last_target > 4096) {
    return *p;
  }
  return 0;
}

// the size of an array that a declaration declares is in the AST
int computed_goto_vla_declared_ok(int n) {
  int* p = NULL;
  void* dest = &&done;
  int row[n];
  (void)&&deref;
  row[0] = 0;
  goto* dest;
done:
  return row[0];
deref:
  return *p;
}

// a size that is not in the AST could change any variable: none is followed,
// and the jump may go to any label
int FP_computed_goto_vla_pointer_any_label_ok(int n) {
  int* p = NULL;
  void* dest = &&done;
  int (*rows)[n] = NULL;
  (void)&&deref;
  goto* dest;
done:
  return rows == NULL;
deref:
  return *p;
}

// [_Generic] evaluates only the association it selects: this is [goto done]
int computed_goto_generic_selects_label_ok(void) {
  int* p = NULL;
  goto* _Generic(0, int: &&done, default: &&deref);
done:
  return 0;
deref:
  return *p;
}
