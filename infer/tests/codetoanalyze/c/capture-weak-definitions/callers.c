/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The functions called here are defined in the other files of this directory, some of them
// several times: weakly, with __attribute__((weak)), strongly, or inline. The linker lets a strong
// definition replace a weak one, so a caller is analyzed with the strong body, whatever the
// capture order and whichever file has the longer name. The _x functions have their weak
// definition in the file with the longer name, the _y functions in the one with the shorter name.

int weak_zero_strong_one_x(void);
int weak_one_strong_zero_x(void);
int inherited_weak_zero_strong_one_x(void);
int pragma_weak_zero_strong_one_x(void);
int weak_zero_strong_one_y(void);
int weak_one_strong_zero_y(void);
int weak_only_zero(void);
int weak_only_one(void);
int strong_zero_strong_one(void);
int weak_zero_weak_one(void);
int c11_inline_zero_weak_one_x(void);
int c11_inline_one_weak_zero_x(void);
int c11_inline_zero_weak_one_y(void);
int c11_inline_one_weak_zero_y(void);
int c11_inline_zero_weak_zero_strong_one(void);
int extern_inline_one_weak_zero_x(void);
int redeclared_inline_one_weak_zero_x(void);
int prototyped_inline_one_weak_zero_x(void);
int extern_inline_one_weak_zero_y(void);
int redeclared_inline_one_weak_zero_y(void);
int prototyped_inline_one_weak_zero_y(void);

void strong_over_weak_x_bad(void) {
  if (weak_zero_strong_one_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void strong_over_buggy_weak_x_ok(void) {
  if (weak_one_strong_zero_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// the weak attribute is on an earlier declaration only, and the definition inherits it
void strong_over_inherited_weak_x_bad(void) {
  if (inherited_weak_zero_strong_one_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// the definition is made weak by a #pragma weak after it
void strong_over_pragma_weak_x_bad(void) {
  if (pragma_weak_zero_strong_one_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void strong_over_weak_y_bad(void) {
  if (weak_zero_strong_one_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void strong_over_buggy_weak_y_ok(void) {
  if (weak_one_strong_zero_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// without a strong definition, the weak one is the body
void weak_only_zero_ok(void) {
  if (weak_only_zero() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void weak_only_one_bad(void) {
  if (weak_only_one() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// Two strong definitions do not link, and two weak ones leave the choice to the link order.
// Infer keeps one of them as before, here the one returning 1.
void one_of_two_strong_bad(void) {
  if (strong_zero_strong_one() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void one_of_two_weak_bad(void) {
  if (weak_zero_weak_one() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// A C99/C11 inline definition emits no symbol, so the weak definition of another file is the body,
// whichever file has the longer name.
void weak_over_c11_inline_x_bad(void) {
  if (c11_inline_zero_weak_one_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void weak_over_buggy_c11_inline_x_ok(void) {
  if (c11_inline_one_weak_zero_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void weak_over_c11_inline_y_bad(void) {
  if (c11_inline_zero_weak_one_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void weak_over_buggy_c11_inline_y_ok(void) {
  if (c11_inline_one_weak_zero_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// strong, weak and C11 inline definitions of one function: the strong one, in every order
void strong_over_weak_and_c11_inline_bad(void) {
  if (c11_inline_zero_weak_zero_strong_one() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// An inline definition with an extern or non-inline declaration in its file is emitted as a strong
// symbol, which replaces the weak definition of another file.
void extern_inline_over_weak_x_bad(void) {
  if (extern_inline_one_weak_zero_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void redeclared_inline_over_weak_x_bad(void) {
  if (redeclared_inline_one_weak_zero_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void prototyped_inline_over_weak_x_bad(void) {
  if (prototyped_inline_one_weak_zero_x() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void extern_inline_over_weak_y_bad(void) {
  if (extern_inline_one_weak_zero_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void redeclared_inline_over_weak_y_bad(void) {
  if (redeclared_inline_one_weak_zero_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void prototyped_inline_over_weak_y_bad(void) {
  if (prototyped_inline_one_weak_zero_y() == 1) {
    int* p = 0;
    *p = 1;
  }
}
