/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Records of the same name declared in different blocks of one function are distinct classes.

namespace local_class_names {

int g_cell;

struct Base {
  virtual int* get() = 0;
};

// The inner S derives from the outer S and has its own x: two fields, not one.
int shadow_derived_field_ok() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct S : Outer {
      long x;
    };
    S s;
    s.Outer::x = 0;
    s.x = 1;
    if (s.Outer::x != 0) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

int shadow_derived_field_bad() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct S : Outer {
      long x;
    };
    S s;
    s.Outer::x = 0;
    s.x = 1;
    if (s.Outer::x == 0) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

int distinct_derived_field_ok() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct T : Outer {
      long x;
    };
    T s;
    s.Outer::x = 0;
    s.x = 1;
    if (s.Outer::x != 0) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

int distinct_derived_field_bad() {
  struct S {
    int x;
  };
  using Outer = S;
  {
    struct T : Outer {
      long x;
    };
    T s;
    s.Outer::x = 0;
    s.x = 1;
    if (s.Outer::x == 0) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

// Each S has its own override of get: the first block must call the first one.
int sibling_override_first_ok() {
  int r = 0;
  {
    struct S : Base {
      int* get() override { return &g_cell; }
    };
    S a;
    r = *a.get();
  }
  {
    struct S : Base {
      int* get() override { return nullptr; }
    };
    S b;
    (void)b.get();
  }
  return r;
}

int sibling_override_first_bad() {
  int r = 0;
  {
    struct S : Base {
      int* get() override { return nullptr; }
    };
    S a;
    r = *a.get();
  }
  {
    struct S : Base {
      int* get() override { return &g_cell; }
    };
    S b;
    (void)b.get();
  }
  return r;
}

// The second S is named S_0, and its get is the one that returns null.
int sibling_override_second_bad() {
  {
    struct S : Base {
      int* get() override { return &g_cell; }
    };
    S a;
    (void)*a.get();
  }
  {
    struct S : Base {
      int* get() override { return nullptr; }
    };
    S b;
    return *b.get();
  }
}

int distinct_override_first_ok() {
  int r = 0;
  {
    struct S : Base {
      int* get() override { return &g_cell; }
    };
    S a;
    r = *a.get();
  }
  {
    struct T : Base {
      int* get() override { return nullptr; }
    };
    T b;
    (void)b.get();
  }
  return r;
}

int distinct_override_first_bad() {
  int r = 0;
  {
    struct S : Base {
      int* get() override { return nullptr; }
    };
    S a;
    r = *a.get();
  }
  {
    struct T : Base {
      int* get() override { return &g_cell; }
    };
    T b;
    (void)b.get();
  }
  return r;
}

// An out-of-line definition of a member class written in the function is Outer::S, not a second
// S of the function: the only direct S keeps its name.
int member_class_keeps_direct_name_bad() {
  {
    struct Outer {
      struct S;
    };
    struct Outer::S {
      int x;
    };
    Outer::S member{};
    (void)member;
  }
  struct S : Base {
    int* get() override { return nullptr; }
  };
  S first;
  return *first.get();
}

// The same in an instantiation, where the instantiated Outer::S is attached to the function.
template <class T>
int member_class_template_bad() {
  {
    struct Outer {
      struct S;
    };
    struct Outer::S {
      int x;
    };
    typename Outer::S member{};
    (void)member;
  }
  struct S : Base {
    int* get() override { return nullptr; }
  };
  S first;
  return *first.get();
}

template int member_class_template_bad<int>();

#if __cplusplus >= 201402L // a generic lambda; this file is also compiled as C++11
// A generic lambda in a function template: the Outer::S of operator()<int> comes from Outer::S
// through two instantiations, and the only direct S keeps its name.
template <class T>
int nested_template_member_bad() {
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
      T* get() { return nullptr; }
    };
    return *S{}.get();
  };
  return f(1);
}

template int nested_template_member_bad<int>();
#endif

// struct S* in Outer declares the S of the function first, so the block's S is the later one.
int injected_first_bad() {
  struct Outer {
    struct S* p;
  };
  {
    struct S : Base {
      int* get() override { return &g_cell; }
    };
    S later;
    (void)later.get();
  }
  struct S : Base {
    int* get() override { return nullptr; }
  };
  S first;
  Outer o{&first};
  (void)o;
  return *first.get();
}

// A later record whose name contains "lambda" is lambda_data_0, which does not look like an
// anonymous lambda's name: it keeps its function qualifier, so the lambda_data_0 of two functions
// stay apart.
int lambda_record_first_bad() {
  {
    struct lambda_data : Base {
      int* get() override { return &g_cell; }
    };
    lambda_data a;
    (void)*a.get();
  }
  {
    struct lambda_data : Base {
      int* get() override { return nullptr; }
    };
    lambda_data b;
    return *b.get();
  }
}

int lambda_record_second_ok() {
  {
    struct lambda_data : Base {
      int* get() override { return &g_cell; }
    };
    lambda_data a;
    (void)*a.get();
  }
  {
    struct lambda_data : Base {
      int* get() override { return &g_cell; }
    };
    lambda_data b;
    return *b.get();
  }
}

int lambda_record_mirror_first_ok() {
  {
    struct lambda_data : Base {
      int* get() override { return &g_cell; }
    };
    lambda_data a;
    (void)*a.get();
  }
  {
    struct lambda_data : Base {
      int* get() override { return &g_cell; }
    };
    lambda_data b;
    return *b.get();
  }
}

int lambda_record_mirror_second_bad() {
  {
    struct lambda_data : Base {
      int* get() override { return &g_cell; }
    };
    lambda_data a;
    (void)*a.get();
  }
  {
    struct lambda_data : Base {
      int* get() override { return nullptr; }
    };
    lambda_data b;
    return *b.get();
  }
}

// A record really named S_0 keeps its name, so the second S is S_1 and does not share the get
// of S_0.
int taken_name_bad() {
  {
    struct S : Base {
      int* get() override { return &g_cell; }
    };
    S a;
    (void)*a.get();
  }
  {
    struct S_0 : Base {
      int* get() override { return &g_cell; }
    };
    S_0 c;
    (void)*c.get();
  }
  {
    struct S : Base {
      int* get() override { return nullptr; }
    };
    S b;
    return *b.get();
  }
}

// FN: records are numbered within one function only, so the local S of each overload is named
// FN_overload_override_bad::S and both overrides of get share one procedure. The int overload
// is fine; the long overload dereferences null.
int FN_overload_override_bad(int) {
  struct S : Base {
    int* get() override { return &g_cell; }
  };
  S s;
  return *s.get();
}

int FN_overload_override_bad(long) {
  struct S : Base {
    int* get() override { return nullptr; }
  };
  S s;
  return *s.get();
}

} // namespace local_class_names
