/* two C files define struct state differently: a C record is identified within its translation
   unit (section 5.3 of website/docs/summary-export.md), so each procedure's signature names its
   own layout */
struct state {
  int count;
};

int bump(struct state* s) {
  s->count = s->count + 1;
  return s->count;
}
