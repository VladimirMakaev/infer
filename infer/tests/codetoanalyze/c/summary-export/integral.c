/* internal values whose integrality comes from different upstream rules (section 12.4 of
   website/docs/summary-export.md) */
extern int lookup(int k);   /* no body: its result is an application */

/* the operands of a division and of a bitwise operation */
int ops(int a, int b) {
  int q = (a + b) / 3;
  int m = (a - b) & 7;
  if (q == 2 && m == 5) return 1;
  return 0;
}

/* the result of a callee declared to return an int */
int call(int k) {
  int v = lookup(k);
  if (v + k == 10) return 1;
  return 0;
}

/* an element read through a pointer to int */
int elem(const int* p, int i) {
  if (i == 2 && p[i] + p[0] == 7) return 1;
  return 0;
}
