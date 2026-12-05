/* the same tag as in tags_a.c, with another layout */
#include <stddef.h>

struct state {
  const char* name;
  long size;
};

long size_of(struct state* s) {
  if (s->name == NULL) return 0;
  return s->size;
}
