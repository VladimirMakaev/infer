#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

struct buf {
  uint8_t* data;
  size_t len;
};

static void maybe_release(struct buf* b, int flag) {
  if (flag) free(b->data);
}

/* latent use after free when flag != 0 */
int use_after(struct buf* b, int flag) {
  maybe_release(b, flag);
  return b->data[0];
}
