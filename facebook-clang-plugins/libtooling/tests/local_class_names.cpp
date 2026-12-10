/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Records of one function that share a name: the first keeps it, later ones
// get their ordinal.

// S, S_0 with the member S_0::In, S_1 declared then defined (one record), and
// the typedef-named T, T_0.
void local_records() {
  struct S {
    int x;
  };
  {
    struct S {
      long y;
      struct In {
        int z;
      };
    };
    S s;
    S::In i;
    (void)s;
    (void)i;
  }
  {
    struct S;
    struct S {
      char c;
    };
  }
  {
    typedef struct {
      int a;
    } T;
  }
  {
    typedef struct {
      int b;
    } T;
  }
}

// A record really named S_0 keeps its name: the second S is S_1.
void taken_name() {
  struct S {
    int x;
  };
  { struct S_0 { int y; }; }
  { struct S { long z; }; }
}

// Another function's S is its own first S.
void other_function() {
  struct S {
    int x;
  };
}

// A lambda's call operator numbers its records apart from the enclosing
// function: S and S_0 in each.
void lambda_and_enclosing() {
  struct S {
    int x;
  };
  { struct S {}; }
  auto f = [] {
    struct S {
      int y;
    };
    { struct S {}; }
  };
  f();
}

// Outer::S is a member class, not a second S: the direct S stays S.
void member_class() {
  {
    struct Outer {
      struct S;
    };
    struct Outer::S {
      int x;
    };
  }
  struct S {
    long y;
  };
}

// The same in a specialization: the direct S of member_class_t<int> stays S.
template <class T>
void member_class_t() {
  {
    struct Outer {
      struct S;
    };
    struct Outer::S {
      T x;
    };
  }
  struct S {
    long y;
  };
}

template void member_class_t<int>();

// A generic lambda in a template: operator()<int> gets an Outer::S through two
// instantiations of the member class, and its direct S stays S.
template <class T>
int nested_template_member() {
  auto f = [](auto a) {
    {
      struct Outer {
        struct S;
      };
      struct Outer::S {
        decltype(a) x;
      };
      typename Outer::S member{a};
      (void)member;
    }
    struct S {
      T y;
    };
    return S{}.y;
  };
  return f(1);
}

template int nested_template_member<int>();

// A friend declaration of a local class declares the function's S first: it
// and its definition stay S, and the block's S is S_0.
void friend_first() {
  struct A {
    friend struct S;
  };
  { struct S { long y; }; }
  struct S {
    int x;
  };
}

// struct S* in Outer declares the function's S first: it and its definition
// stay S, and the block's S is S_0.
void injected_first() {
  struct Outer {
    struct S *p;
  };
  { struct S { long y; }; }
  struct S {
    int x;
  };
}
