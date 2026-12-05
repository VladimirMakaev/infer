#include <stddef.h>
struct pt { int x; int y; };

int ptr_arith(int* p) {
  int* q = p + 2;
  return *q + p[1];
}

int by_value(struct pt s) { return s.x - s.y; }

void swap(int* a, int* b) {
  int t = *a;
  *a = *b;
  *b = t;
}

int alias_caller(void) {
  int v = 1;
  swap(&v, &v);
  return v;
}

/* *pp is cleared: the cell *p was read before the call and is unreachable after it */
int take(int** pp) {
  int* p = *pp;
  *pp = NULL;
  return *p;
}
