#include <string.h>

/* memset checks n <= 4, the last index included (section 9.2) */
void zero_prefix(int n) {
  char b[4];
  memset(b, 0, n);
}
