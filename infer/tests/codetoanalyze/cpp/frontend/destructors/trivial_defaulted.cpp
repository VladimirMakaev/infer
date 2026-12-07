/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace trivial_defaulted {

// Destructors that are trivial although user-declared: clang never defines them. A call to one
// translates it with an empty body.

template <class T>
struct View {
  T* data;
  ~View() = default;
};

struct Plain {
  int* data;
  ~Plain() = default;
};

// Destructors that are not trivial, or not called: nothing is made up for them.

struct UserProvided {
  int* data;
  ~UserProvided() {}
};

struct DefinedElsewhere {
  int* data;
  // even if it is defined as [= default] in another file, it is not trivial here
  ~DefinedElsewhere();
};

struct VirtualDefaulted {
  int* data;
  virtual ~VirtualDefaulted() = default;
};

template <class T>
struct DefaultedWithNonTrivialMember {
  View<T> view;
  UserProvided member;
  ~DefaultedWithNonTrivialMember() = default;
};

struct Deleted {
  int* data;
  ~Deleted() = delete;
};

// clang declares this implicit trivial destructor for the constructor below; as before, it gets
// no body, even when it is called explicitly
struct ImplicitTrivial {
  int* data;
};

struct ConstructsImplicitTrivial {
  ImplicitTrivial member;
  ConstructsImplicitTrivial() {}
};

struct DerivedFromView : View<int> {
  int* other;
  ~DerivedFromView() { other = nullptr; }
};

struct HasViewMember {
  View<int> view;
  int* other;
  ~HasViewMember() { other = nullptr; }
};

template <class T>
struct Pod {
  T value;
  Pod() = default;
  ~Pod() = default;
};

// Only destructors that a translated call reaches get a body, including calls made by the
// destructor of a derived class or of an enclosing object.

struct NeverDestroyed {
  int* data;
  ~NeverDestroyed() = default;
};

template <class T>
struct BaseOnly {
  T* data;
  ~BaseOnly() = default;
};

struct MemberOnly {
  int* data;
  ~MemberOnly() = default;
};

struct DerivedWithMember : BaseOnly<int> {
  MemberOnly member;
  ~DerivedWithMember() {}
};

// Objects that may reach unsigned char, char or enum storage keep their trivial destructors
// undefined: copying an indeterminate value of these types is allowed, which Pulse cannot tell.

enum class Small : unsigned char { zero };

struct Point {
  int x;
  int y;
};

struct Packet {
  int length;
  unsigned char header[4];
};

View<int> make_view(int* p);

void take_view(View<int> v);

void locals_trivial(int* p) {
  View<int> v{p};
  Plain q{p};
}

void temporaries_trivial(int* p) {
  make_view(p);
  take_view(make_view(p));
}

void delete_trivial(View<int>* v) { delete v; }

void explicit_call_trivial(View<int>* v) { v->~View(); }

void bases_and_members_trivial() {
  DerivedFromView d;
  HasViewMember h;
}

void non_trivial(int* p) {
  UserProvided u{p};
  DefinedElsewhere e{p};
  VirtualDefaulted vd;
  DefaultedWithNonTrivialMember<int> m;
}

Deleted* deleted() { return new Deleted; }

void implicit_trivial() { ConstructsImplicitTrivial c; }

void explicit_call_implicit_trivial(ImplicitTrivial* p) { p->~ImplicitTrivial(); }

NeverDestroyed* never_destroyed(int* p) { return new NeverDestroyed{p}; }

void base_and_member_only() { DerivedWithMember d; }

void views_that_may_reach_bytes(unsigned char* u, char* c, Small* e, Packet* packet) {
  View<unsigned char> vu{u};
  View<char> vc{c};
  View<Small> ve{e};
  View<Packet> vp{packet};
}

void view_of_struct_without_bytes(Point* point) { View<Point> v{point}; }

int default_and_value_initialization() {
  Pod<int> d;
  Pod<int> v{};
  return v.value;
}

} // namespace trivial_defaulted
