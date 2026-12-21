/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <set>
#include <string>
#include <vector>

// A self-assignment has no other object to move from: the advice to move
// instead would be a self-move.
namespace self_assignment {

std::set<int> make_set();
std::vector<int> make_vector();
std::set<int>* pick(std::set<int>* a, std::set<int>* b);

struct Guarded {
  std::vector<int> v;
  std::string name;
  Guarded() = default;
  Guarded(const Guarded&) = default;
  Guarded& operator=(const Guarded& other) {
    if (this != &other) {
      v = other.v;
      name = other.name;
    }
    return *this;
  }
};
Guarded make_guarded();

struct Plain {
  std::vector<int> v;
  std::string name;
};
Plain make_plain();

struct Holder {
  std::vector<int> f;
  int n;
};

struct Outer {
  Holder holder;
};

int local_ok() {
  std::set<int> s = make_set();
  s = s;
  return s.size();
}

int in_loop_ok(int n) {
  std::set<int> s = make_set();
  for (int i = 0; i < n; i++) {
    s = s;
  }
  return s.size();
}

int guarded_operator_ok() {
  Guarded g = make_guarded();
  g = g;
  return g.v.size();
}

int implicit_operator_ok() {
  Plain p = make_plain();
  p = p;
  return p.v.size();
}

int field_ok() {
  Holder h;
  h.f = make_vector();
  h.f = h.f;
  return h.f.size();
}

int nested_field_ok() {
  Outer outer;
  outer.holder.f = make_vector();
  outer.holder.f = outer.holder.f;
  return outer.holder.f.size();
}

// controls: the same assignments between two objects copy, and the source is
// not used afterwards
int local_bad() {
  std::set<int> s = make_set();
  std::set<int> t;
  t = s;
  return t.size();
}

int through_reference_bad() {
  std::set<int> s = make_set();
  std::set<int> t;
  std::set<int>& r = s;
  t = r;
  return t.size();
}

int guarded_operator_bad() {
  Guarded g = make_guarded();
  Guarded h;
  h = g;
  return h.v.size();
}

int implicit_operator_bad() {
  Plain p = make_plain();
  Plain q;
  q = p;
  return q.v.size();
}

int field_bad() {
  Holder h;
  Holder g;
  g.f = make_vector();
  h.f = g.f;
  return h.f.size();
}

int array_element_bad() {
  std::set<int> a[2];
  a[0] = make_set();
  a[1] = a[0];
  return a[1].size();
}

struct Pair {
  std::vector<int> a;
  std::vector<int> b;
};

// the source is the destination on one path only: the other path copies from
// a field that is not used afterwards
int field_join_bad(bool alias) {
  Pair p;
  p.a = make_vector();
  p.b = make_vector();
  std::vector<int>& r = alias ? p.a : p.b;
  p.a = r;
  return p.a.size();
}

// The frontend drops derived-to-base conversions, so the two Base subobjects of
// a Split are one expression: the copies between them are still reported.
struct Base {
  std::vector<int> v;
};
struct Left : Base {};
struct Right : Base {};
struct Split : Left, Right {};

struct SplitHolder {
  Split s;
};

int distinct_base_subobjects_bad() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  static_cast<Base&>(static_cast<Left&>(x)) =
      static_cast<Base&>(static_cast<Right&>(x));
  return static_cast<Left&>(x).v.size();
}

int distinct_base_subobject_through_reference_bad() {
  Split x;
  Base& r = static_cast<Right&>(x);
  r.v = make_vector();
  static_cast<Base&>(static_cast<Left&>(x)) = r;
  return static_cast<Left&>(x).v.size();
}

int distinct_base_subobjects_of_field_bad() {
  SplitHolder h;
  static_cast<Right&>(h.s).v = make_vector();
  static_cast<Base&>(static_cast<Left&>(h.s)) =
      static_cast<Base&>(static_cast<Right&>(h.s));
  return static_cast<Left&>(h.s).v.size();
}

int distinct_base_members_bad() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  static_cast<Left&>(x).v = static_cast<Right&>(x).v;
  return static_cast<Left&>(x).v.size();
}

// the same copies, with the conversions hidden by a subscript or by a round
// trip through void*, which give the expressions the base's type
int distinct_base_subobjects_subscript_bad() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  static_cast<Base*>(static_cast<Left*>(&x))[0] =
      static_cast<Base*>(static_cast<Right*>(&x))[0];
  return static_cast<Left&>(x).v.size();
}

int distinct_base_subobjects_void_round_trip_bad() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  *static_cast<Base*>(
      static_cast<void*>(static_cast<Base*>(static_cast<Left*>(&x)))) =
      *static_cast<Base*>(static_cast<Right*>(&x));
  return static_cast<Left&>(x).v.size();
}

int distinct_base_members_subscript_bad() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  static_cast<Base*>(static_cast<Left*>(&x))[0].v =
      static_cast<Base*>(static_cast<Right*>(&x))[0].v;
  return static_cast<Left&>(x).v.size();
}

int distinct_base_members_void_round_trip_bad() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  static_cast<Base*>(
      static_cast<void*>(static_cast<Base*>(static_cast<Left*>(&x))))
      ->v = static_cast<Right&>(x).v;
  return static_cast<Left&>(x).v.size();
}

// The frontend drops the conversion of an index to bool, so each copy below
// reads the same variable in both subscripts, between distinct elements.
int distinct_elements_bool_index_bad() {
  std::vector<int> a[3];
  int index = 2;
  a[1] = make_vector();
  a[index] = a[static_cast<bool>(index)];
  return a[index].size();
}

int distinct_elements_bool_index_member_bad() {
  Holder a[3];
  int index = 2;
  a[1].f = make_vector();
  a[index].f = a[static_cast<bool>(index)].f;
  return a[index].f.size();
}

int distinct_elements_bool_index_receiver_bad() {
  std::vector<int> a[3];
  int index = 2;
  a[index] = make_vector();
  a[static_cast<bool>(index)] = a[index];
  return a[1].size();
}

// the two indices are 1 and 0: the float cannot hold n
int distinct_elements_float_index_bad() {
  std::vector<int> a[3];
  int n = 16777217;
  int direct = n - 16777216;
  int converted = static_cast<int>(static_cast<float>(n)) - 16777216;
  a[converted] = make_vector();
  a[direct] = a[converted];
  return a[direct].size();
}

// The frontend drops the conversions of the pointers to bool, so the true
// branch takes the two pointers as equal while they point to distinct locals.
int distinct_locals_bool_pointers_bad() {
  std::set<int> s;
  std::set<int> t = make_set();
  std::set<int>* p = &t;
  if (static_cast<bool>(p) == static_cast<bool>(&s)) {
    s = *p;
  }
  return s.size();
}

int distinct_locals_bool_pointers_unknown_bad() {
  std::set<int> s;
  std::set<int> t = make_set();
  std::set<int>* p = pick(&s, &t);
  if (static_cast<bool>(p) == static_cast<bool>(&s)) {
    s = *p;
  }
  return s.size();
}

// Self-assignments that are one object only through a reference, a pointer, an
// index or a base conversion: the operands are not the same expression, or the
// expression can denote distinct objects, as in the controls above.
int FP_through_reference_ok() {
  std::set<int> s = make_set();
  std::set<int>& r = s;
  s = r;
  return s.size();
}

int FP_field_through_reference_ok() {
  Holder h;
  h.f = make_vector();
  std::vector<int>& r = h.f;
  h.f = r;
  return h.f.size();
}

int FP_through_pointer_ok() {
  std::set<int> s = make_set();
  std::set<int>* p = &s;
  s = *p;
  return s.size();
}

int FP_equal_pointer_ok() {
  std::set<int> s = make_set();
  std::set<int> t = make_set();
  std::set<int>* p = pick(&s, &t);
  if (p == &s) {
    s = *p;
  }
  return s.size() + t.size();
}

int FP_member_through_pointer_ok() {
  Holder h;
  h.f = make_vector();
  Holder* p = &h;
  p->f = h.f;
  return p->f.size();
}

int FP_array_element_ok(int i) {
  std::set<int> a[4];
  a[i] = make_set();
  a[i] = a[i];
  return a[i].size();
}

int FP_same_base_subobject_ok() {
  Split x;
  static_cast<Right&>(x).v = make_vector();
  static_cast<Base&>(static_cast<Right&>(x)) =
      static_cast<Base&>(static_cast<Right&>(x));
  return static_cast<Right&>(x).v.size();
}

} // namespace self_assignment

// The copy model of this suite (ns::creates_copy) also matches a function
// taking a record by value: analysing the call must complete.
namespace ns {
struct CopiedRecord {
  int items[32];
};
void creates_copy_of_record(int id, CopiedRecord record);
} // namespace ns

namespace self_assignment {

void copy_model_record_by_value_ok() {
  ns::CopiedRecord record = {{0}};
  ns::creates_copy_of_record(1, record);
}

} // namespace self_assignment
