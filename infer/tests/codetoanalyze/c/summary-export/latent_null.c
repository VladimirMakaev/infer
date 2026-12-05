#include <stddef.h>

static const char* name_of(int id) {
  if (id == 1) return "one";
  if (id == 2) return "two";
  return NULL; /* unknown ids have no name */
}

/* latent null dereference: name_of returns NULL when id is not 1 or 2 */
int first_char(int id) {
  const char* n = name_of(id);
  return n[0];
}
