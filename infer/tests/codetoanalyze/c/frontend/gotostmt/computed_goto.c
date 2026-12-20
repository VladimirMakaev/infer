/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int next_op(void);

// both jumps go through one dispatch node, which compares the index with
// each entry of the static jump table
int computed_goto_table(int x) {
  static void* const targets[] = {&&inc, &&done};
  goto* targets[next_op()];
inc:
  x++;
  goto* targets[next_op()];
done:
  return x;
}

// a constant index, or a pointer only ever set to one label, jumps to it
int computed_goto_single_target(int x) {
  static void* const targets[] = {&&inc, &&done};
  void* dest = &&done;
  if (x) {
    goto* targets[0];
  }
  goto* dest;
inc:
  x++;
done:
  return x;
}

// the dispatch node compares the pointer with the address of each label it
// may hold
int computed_goto_value(int x) {
  void* next = x ? &&inc : &&done;
  goto* next;
inc:
  x++;
done:
  return x;
}

// a pointer of unknown origin may be the address of any label whose address
// is taken, but not of one only named in [sizeof]
int computed_goto_unknown(int x, void** where) {
  (void)&&inc;
  (void)&&done;
  (void)sizeof(&&never);
  goto** where;
inc:
  x++;
done:
  return x;
never:
  return 0;
}

// [goto *&&l] is [goto l]
int computed_goto_constant_target(int x) {
  void* other = &&other_label;
  goto*&& done;
other_label:
  x++;
done:
  return x;
}

// only the arm of [__builtin_choose_expr] that its constant selects is
// translated
int computed_goto_choose_expr(int x) {
  void* dest = __builtin_choose_expr(1, &&done, &&inc);
  goto* dest;
inc:
  x++;
done:
  return x;
}

// [sizeof] evaluates the size of a variable length array, which is not
// translated: [dest] may then hold the address of any label
int computed_goto_vla_size(int x, int n) {
  void* dest = &&done;
  (void)sizeof(int[((dest = &&inc), n)]);
  goto* dest;
inc:
  x++;
done:
  return x;
}

// clang evaluates the size of a variable length array behind a pointer, which
// is not in the AST and may take any label's address: no pointer is followed,
// and a jump of unknown origin may go to any label
int computed_goto_vla_pointer(int x, int n) {
  void* dest = &&done;
  int (*rows)[((dest = &&inc), n)] = 0;
  goto* dest;
inc:
  x++;
done:
  return x + (rows == 0);
}

// the address of a label that only a comparison reads stays unknown
int label_address_compared(void) {
  if ((unsigned long)&&done > 4096) {
    return 1;
  }
done:
  return 0;
}
