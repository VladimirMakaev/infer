/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false negatives. Two block-local classes of one function that share a
// name (here `S` and the inner `S : Outer`) get the same type name in the
// capture, so `Outer::x` and the inner class's own `x` become one field. A
// write to one then hides an uninitialized read of the other. The same classes
// with distinct names report both reads; reading the field that was written is
// silent.

namespace block_local_class_name {

int FN_same_name_read_base_field_bad() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct S : Outer {
      long x;
      int read_base() { return this->Outer::x; }
    };
    S s;
    s.x = 1;
    return s.read_base();
  }
}

int FN_same_name_read_own_field_bad() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct S : Outer {
      long x;
      long read_own() { return this->x; }
    };
    S s;
    s.Outer::x = 1;
    return (int)s.read_own();
  }
}

int distinct_names_read_base_field_bad() {
  struct S {
    int x;
  };
  {
    struct T : S {
      long y;
      int read_base() { return this->S::x; }
    };
    T t;
    t.y = 1;
    return t.read_base();
  }
}

int distinct_names_read_own_field_bad() {
  struct S {
    int x;
  };
  {
    struct T : S {
      long y;
      long read_own() { return this->y; }
    };
    T t;
    t.S::x = 1;
    return (int)t.read_own();
  }
}

int same_name_read_written_field_ok() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct S : Outer {
      long x;
      int read_base() { return this->Outer::x; }
    };
    S s;
    s.Outer::x = 1;
    return s.read_base();
  }
}

} // namespace block_local_class_name
