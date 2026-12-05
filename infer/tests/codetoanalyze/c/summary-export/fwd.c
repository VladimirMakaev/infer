/* a record only declared in this translation unit: the export names it, opaque (section 5.3) */
struct handle;

struct handle* open_handle(void);

int use_handle(struct handle* h, int n) {
  if (h == 0) {
    return -1;
  }
  return n;
}
