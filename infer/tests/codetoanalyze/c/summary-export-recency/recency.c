/* Pulse keeps at most N fields of an object (--pulse-recency-limit, 2 for this example): after the
   second call to w, the post no longer binds s->a, which the pre reads */
struct S { int a, b, c, d, e, f, g, h; };

void w(struct S* s) { s->a = 1; s->b = 2; s->c = 3; s->d = 4; s->e = 5; s->f = 6; s->g = 7; s->h = 8; }

int f3(struct S* s) {
  w(s);
  int x = s->a;
  w(s);
  return x;
}
