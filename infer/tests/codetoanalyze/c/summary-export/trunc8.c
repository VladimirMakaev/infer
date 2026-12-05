#include <stddef.h>

/* false positive: the analysis does not model the truncating cast, so y == 256 looks feasible */
int trunc8(int x) {
  int y = (unsigned char)(x + 1);
  int* p = NULL;
  if (y == 256) return *p; /* unreachable natively: y is in [0, 255] */
  return 0;
}

/* the false positive of trunc8 on the path where p is not NULL; the dereference at the end also
   crashes, for real, when p is NULL */
int trunc8_guarded(int* p, int x) {
  int* q = p;
  if (p != NULL) {
    int y = (unsigned char)(x + 1);
    if (y == 256) q = NULL;
  }
  return *q;
}
