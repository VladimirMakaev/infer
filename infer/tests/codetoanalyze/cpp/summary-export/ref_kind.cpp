#include <memory>

struct Pair {
  int first;
  int second;
};

/* how each formal is declared (ref_kind, section 5.2): l and c are lvalue references, r is an
   rvalue reference, v and n are passed by value; v has the type of a reference to Pair all the
   same */
int sum_pairs(Pair& l, const Pair& c, Pair&& r, Pair v, int n) {
  return l.first + c.first + r.first + v.first + n;
}

/* a move-only class passed by value: ref_kind value, the type a reference to the class */
int take_owner(std::unique_ptr<int> p) { return p ? *p : 0; }
