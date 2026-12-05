#include <stddef.h>

/* false positive: Pulse treats x + 1 as unbounded, so y == 0 && x != 255 looks feasible */
int wrap8(unsigned char x) {
  unsigned char y = (unsigned char)(x + 1);
  int* p = NULL;
  if (y == 0 && x != 255) return *p; /* unreachable natively */
  return 0;
}
