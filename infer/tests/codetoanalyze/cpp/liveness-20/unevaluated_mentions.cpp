/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Reporting controls for a store whose only mention is UNEVALUATED, in a
// template instantiation that also discards an `if constexpr` branch.
//
// In an instantiation clang empties the discarded arm, so a read that lived
// only there leaves nothing behind. The declaration's referenced-but-not-used
// pair of bits is the only remaining sign of it -- and the same pair describes
// a local named only in `decltype`, which is a dead store and must be
// reported. The exporter tells them apart: for each discarded arm it lists the
// locals that the same arm of the template certainly reads, so only such a
// read is forgiven and every unevaluated mention below keeps reporting.

namespace unevaluated_mentions {

void consume(int);

// the read of `value` is in the arm this instantiation discarded, so the store
// is live in `live_in_one_ok<true>`
template <bool B>
int live_in_one_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return 0;
}

// the same with the read in a discarded `else`
template <bool B>
int live_in_else_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(0);
  } else {
    consume(value);
  }
  return 0;
}

// LIMITATION: the discarded arm is in a lambda of the instantiation, which no
// longer captures `value`; a lambda's arms are looked at for the lambda's own
// locals only, so this is still reported
template <bool B>
int FP_captured_in_discarded_arm_ok(int* p) {
  int value = *p;
  [&]() {
    if constexpr (B) {
      consume(value);
    }
  }();
  return 0;
}

// a local of a lambda in the instantiation, read in the lambda's discarded arm
template <bool B>
int lambda_local_ok(int* p) {
  return [p]() {
    int value = *p;
    if constexpr (B) {
      consume(value);
    }
    return 0;
  }();
}

// named only by decltype, and only in the arm this instantiation discards:
// no instantiation reads it, so the store is dead
template <bool B>
int type_only_in_discarded_arm_bad(int* p) {
  int never_read = *p;
  if constexpr (B) {
    decltype(never_read) other = 0;
    consume(other);
  }
  return 0;
}

// only assigned in the discarded arm: the first store is dead in every
// instantiation
template <bool B>
int assigned_in_discarded_arm_bad(int* p) {
  int value = *p;
  if constexpr (B) {
    value = 1;
  }
  return 0;
}

// LIMITATION: read only in the discarded arm, but also named by a decltype
// outside it; a local named outside the arm is kept reported, the conservative
// side when its mentions disagree, although the decltype reads nothing
template <bool B>
int FP_type_and_discarded_read_ok(int* p) {
  int value = *p;
  decltype(value) result = 0;
  if constexpr (B) {
    consume(value);
  }
  return result;
}

// `never_read` is named only by decltype, which evaluates nothing: the
// initializer's value is never used in any instantiation.
template <bool B>
int type_only_bad(int* p) {
  int never_read = *p;
  decltype(never_read) result = *p + 1;
  if constexpr (B) {
    consume(0);
  }
  return result;
}

// the discarded arm is nested inside another, and still unrelated to the local
template <bool B>
int nested_type_only_bad(int* p) {
  int never_read = *p;
  decltype(never_read) result = *p + 1;
  if constexpr (B) {
    if constexpr (!B) {
      consume(0);
    }
  }
  return result;
}

// decltype in a template argument
template <class T>
struct box {
  T t;
};

template <bool B>
int template_argument_type_only_bad(int* p) {
  int never_read = *p;
  box<decltype(never_read)> result{*p + 1};
  if constexpr (B) {
    consume(0);
  }
  return result.t;
}

// the GNU spelling of decltype
template <bool B>
int typeof_only_bad(int* p) {
  int never_read = *p;
  __typeof__(never_read) result = *p + 1;
  if constexpr (B) {
    consume(0);
  }
  return result;
}

// a requires-expression is unevaluated as well
template <bool B>
int requires_only_bad(int* p) {
  int never_read = *p;
  if constexpr (B && requires { never_read + 1; }) {
    consume(0);
  }
  return 0;
}

// noexcept is unevaluated too, but unlike decltype it is an expression, so the
// mention does survive instantiation
template <bool B>
bool noexcept_only_bad(int* p) {
  int never_read = *p;
  if constexpr (B) {
    consume(0);
  }
  return noexcept(never_read);
}

// the operator() of a generic lambda is a member function template
struct disabled {
  static constexpr bool enabled = false;
};

int generic_type_only_bad(int* p) {
  auto function = [p](auto tag) {
    int never_read = *p;
    decltype(never_read) result = *p + 1;
    if constexpr (decltype(tag)::enabled) {
      consume(0);
    }
    return result;
  };
  return function(disabled{});
}

// an ordinary member of a class template
template <bool B>
struct holder {
  int member_type_only_bad(int* p) {
    int never_read = *p;
    decltype(never_read) result = *p + 1;
    if constexpr (B) {
      consume(0);
    }
    return result;
  }
};

// dead in every instantiation, and named nowhere at all
template <bool B>
int dead_in_all_bad(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(0);
  } else {
    consume(1);
  }
  return 0;
}

// dead on its own terms: overwritten before the only read
template <bool B>
int overwritten_bad(int* p) {
  int value = *p;
  value = 1;
  if constexpr (B) {
    consume(0);
  }
  return value;
}

// the same shape outside a template, where the discarded branch is translated
// and the existing handling applies
int non_template_bad(int* p) {
  int value = *p;
  if (false) {
    consume(0);
  }
  return 0;
}

// KNOWN, upstream policy: a mention in an unevaluated operand counts as a use,
// so a sizeof-only local is silent. Recorded here to keep the sizeof case and
// the decltype case visibly apart -- they are not treated alike.
template <bool B>
int size_only_ok(int* p) {
  int never_read = *p;
  if constexpr (B) {
    consume(0);
  }
  return sizeof(never_read);
}

// Attests which standard this directory compiles at: exactly one of these is
// translated, so the expected output names it and a change to the Makefile's
// -std is visible as a diff rather than passing quietly. `if constexpr` is
// C++17, and the reports above are the same under -std=c++17; only C++20 is
// gated here, because a sibling directory for C++17 would need its own copy
// of this file.
#if __cplusplus == 201703L
int cxx17_arm_attestation_bad(int* p) {
  int value = *p;
  return 0;
}
#else
int cxx20_arm_attestation_bad(int* p) {
  int value = *p;
  return 0;
}
#endif

int instantiate(int* p) {
  live_in_one_ok<true>(p);
  live_in_one_ok<false>(p);
  live_in_else_ok<true>(p);
  FP_captured_in_discarded_arm_ok<false>(p);
  lambda_local_ok<false>(p);
  type_only_in_discarded_arm_bad<false>(p);
  assigned_in_discarded_arm_bad<false>(p);
  FP_type_and_discarded_read_ok<false>(p);
  template_argument_type_only_bad<false>(p);
  typeof_only_bad<false>(p);
  requires_only_bad<false>(p);
  dead_in_all_bad<true>(p);
  dead_in_all_bad<false>(p);
  overwritten_bad<false>(p);
  size_only_ok<false>(p);
  return type_only_bad<false>(p) + nested_type_only_bad<false>(p) +
         (noexcept_only_bad<false>(p) ? 1 : 0) + generic_type_only_bad(p) +
         holder<false>{}.member_type_only_bad(p);
}

} // namespace unevaluated_mentions
