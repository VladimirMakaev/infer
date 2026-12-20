/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A store read only in the branch of an `if constexpr` that the instantiation
// discards is forgiven only when the stored value certainly reaches that read
// in an instantiation taking the branch. Each _bad case below breaks that path
// or the read, so its store stays reported in both specializations.

namespace discarded_branch_paths {

void consume(int);
void stop_by_throwing() { throw 1; }
void stop_now() __attribute__((noreturn));
void stop_now() { __builtin_trap(); }
void sink(int = (throw 1, 0));
extern volatile int spin;

// live in <true>
template <bool B>
void plain_read_ok(int* p) {
  int v = *p;
  if constexpr (B) {
    consume(v);
  }
}

template <bool B>
void type_only_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    (void)sizeof(v);
  }
}

template <bool B>
void return_in_branch_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    if (true)
      return;
    consume(v);
  }
}

template <bool B>
void return_before_branch_bad(int* p) {
  int v = *p;
  if (true)
    return;
  if constexpr (B) {
    consume(v);
  }
}

template <bool B>
void same_condition_returns_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    return;
  }
  if constexpr (B) {
    consume(v);
  }
}

template <bool B>
void overwritten_before_branch_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    v = p[1];
  }
  if constexpr (B) {
    consume(v);
  }
}

template <bool B>
void conditional_goto_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    if (true)
      goto done;
    consume(v);
  }
done:
  return;
}

template <bool B>
void labeled_goto_bad(int* p) {
  int v = *p;
entry: {
  goto done;
}
  if constexpr (B) {
    consume(v);
  }
done:
  return;
}

template <bool B>
void statement_expr_goto_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    ({ goto done; });
    consume(v);
  }
done:
  return;
}

template <bool B>
void branch_with_throw_init_bad(int* p) {
  int v = *p;
  if constexpr (int init = (throw 1, 0); B) {
    consume(v);
  }
}

// builtins that read no stored value at run time
template <bool B>
void builtin_constant_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    (void)__builtin_constant_p(v);
  }
}

template <bool B>
void builtin_assume_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    __builtin_assume(v != 0);
  }
}

template <bool B>
void builtin_object_size_bad(int* p) {
  int* v = p + 1;
  if constexpr (B) {
    (void)__builtin_object_size(v, 0);
  }
}

template <bool B>
void comma_direct_throw_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    (throw 1, consume(v));
  }
}

template <bool B>
void comma_throwing_call_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    (stop_by_throwing(), consume(v));
  }
}

template <bool B>
void noreturn_pointer_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    void (*stop)() __attribute__((noreturn)) = &stop_now;
    stop();
    consume(v);
  }
}

template <bool B>
void constant_false_loop_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    while (false)
      consume(v);
  }
}

template <bool B>
void constant_true_loop_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    while (true) {
      (void)spin;
    }
    consume(v);
  }
}

template <bool B>
void lambda_throw_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    [] { throw 1; }();
    consume(v);
  }
}

template <bool B>
void default_arg_throw_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    sink();
    consume(v);
  }
}

template <bool B>
void nested_same_cond_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    if constexpr (!B)
      consume(v);
  }
}

template <bool B>
void contradictory_cond_bad(int* p) {
  int v = *p;
  if constexpr (B && !B) {
    consume(v);
  }
}

template <bool B>
void static_tls_bad(int* p) {
  static int s = *p;
  thread_local int t = *p;
  int v = *p;
  if constexpr (B) {
    consume(s);
    consume(t);
    (void)sizeof(v);
  }
}

struct Pair {
  int x;
  int y;
};

// LIMITATION: `ref` is read in the discarded branch, but only after a call, so
// its read is not shown to be reached and the binding is still reported
template <bool B>
void FP_binding_and_ref_ok(int* p) {
  auto [a, b] = Pair{*p, *p};
  int& ref = *p;
  if constexpr (B) {
    consume(a);
    consume(ref);
  }
}

#define INSTANTIATE(F)       \
  template void F<false>(int*); \
  template void F<true>(int*);
INSTANTIATE(plain_read_ok)
INSTANTIATE(type_only_bad)
INSTANTIATE(return_in_branch_bad)
INSTANTIATE(return_before_branch_bad)
INSTANTIATE(same_condition_returns_bad)
INSTANTIATE(overwritten_before_branch_bad)
INSTANTIATE(conditional_goto_bad)
INSTANTIATE(labeled_goto_bad)
INSTANTIATE(statement_expr_goto_bad)
INSTANTIATE(branch_with_throw_init_bad)
INSTANTIATE(builtin_constant_bad)
INSTANTIATE(builtin_assume_bad)
INSTANTIATE(builtin_object_size_bad)
INSTANTIATE(comma_direct_throw_bad)
INSTANTIATE(comma_throwing_call_bad)
INSTANTIATE(noreturn_pointer_bad)
INSTANTIATE(constant_false_loop_bad)
INSTANTIATE(constant_true_loop_bad)
INSTANTIATE(lambda_throw_bad)
INSTANTIATE(default_arg_throw_bad)
INSTANTIATE(nested_same_cond_bad)
INSTANTIATE(contradictory_cond_bad)
INSTANTIATE(static_tls_bad)
INSTANTIATE(FP_binding_and_ref_ok)

// two locals declared at one position share a name in Infer, so the read of
// the first cannot forgive anything; the second is only measured by sizeof
#define TWO_SCOPES(FIRST, SECOND)            \
  {                                          \
    int v = *p;                              \
    if constexpr (B) {                       \
      FIRST;                                 \
    }                                        \
  }                                          \
  {                                          \
    int v = *p;                              \
    if constexpr (B) {                       \
      SECOND;                                \
    }                                        \
  }
template <bool B>
void macro_sibling_bad(int* p) {
  TWO_SCOPES(consume(v), (void)sizeof(v))
}
INSTANTIATE(macro_sibling_bad)

// the same with two declarations moved to one line by #line (keep last: the
// directive renumbers the rest of the file)
template <bool B>
void line_remapped_sibling_bad(int* p) {
#line 300
  {
    int v = *p;
    if constexpr (B) {
      consume(v);
    }
  }
#line 300
  {
    int v = *p;
    if constexpr (B) {
      (void)sizeof(v);
    }
  }
}
INSTANTIATE(line_remapped_sibling_bad)

} // namespace discarded_branch_paths
