#include <stddef.h>
#include <stdlib.h>

/* exit disjuncts: the path ends the program */
int checked_div(int a, int b) {
  if (b == 0) abort();
  return a / b;
}

int exit_on_seven(int v) {
  if (v == 7) exit(3);
  return v + 1;
}

/* latent invalid access: p is dereferenced, then compared with NULL */
int deref_then_check(int* p) {
  int x = *p;
  if (p == NULL) return -1;
  return x;
}
