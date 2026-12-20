/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A local read first in the discarded branch is forgiven only when the
// template names it nowhere outside that branch, and has nothing outside it
// that the search for mentions does not look into.

namespace discarded_branch_mentions {

void consume(int);

template <class T>
int tag() {
  return 0;
}

// every form the search looks into, naming `other`: `value` is still forgiven
template <bool B>
int named_other_ok(int* p) {
  int value = *p;
  int other = p[1];
  if constexpr (B) {
    consume(value);
  }
  decltype(other) a = 0;
  __typeof__(other) b = 0;
  using T = decltype(other);
  int c = static_cast<decltype(other)>(1) + (decltype(other))2 +
          (int)sizeof(other) + (int)alignof(decltype(other));
  delete new decltype(other)(3);
  int d = tag<decltype(other)>();
  int e = [&] { return (int)sizeof(other); }();
  int f = [n = sizeof(other)] { return (int)n; }();
  int g = [](decltype(other) x) { return x; }(4);
  consume(other);
  return a + b + T{} + c + d + e + f + g;
}

// named again only inside the branch
template <bool B>
void mentioned_again_in_branch_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
    (void)sizeof(value);
  }
}

// LIMITATION (each FP_ below): `value` is read only in the discarded arm but
// is also named outside it, by a form that reads nothing; a local named
// outside the arm stays reported, the conservative side when its mentions
// disagree

template <bool B>
int FP_typeof_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  __typeof__(value) result = 0;
  return result;
}

template <bool B>
int FP_alias_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  using T = decltype(value);
  return T{};
}

template <bool B>
int FP_cast_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return static_cast<decltype(value)>(0);
}

// (sizeof(value) itself counts as a use upstream, see size_only_ok in
// unevaluated_mentions.cpp, so only the type form makes a tie)
template <bool B>
int FP_sizeof_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return (int)sizeof(decltype(value));
}

template <bool B>
int FP_alignof_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return (int)alignof(decltype(value));
}

template <bool B>
void FP_new_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  delete new decltype(value)(0);
}

template <bool B>
int FP_template_argument_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return tag<decltype(value)>();
}

template <bool B>
int FP_lambda_body_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return [] { return (int)sizeof(value); }();
}

template <bool B>
int FP_lambda_capture_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return [n = sizeof(decltype(value))] { return (int)n; }();
}

template <bool B>
int FP_lambda_parameter_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return [](decltype(value) x) { return x; }(0);
}

// LIMITATION (both below): `value` is named nowhere else, but a construct
// outside the arm that the search does not look into (a local class, a type
// trait) could name it, so it stays reported

template <bool B>
int FP_local_class_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  struct Local {
    int field;
  };
  return Local{0}.field;
}

template <bool B>
int FP_type_trait_ok(int* p) {
  int value = *p;
  if constexpr (B) {
    consume(value);
  }
  return __is_same(int, long) ? 1 : 0;
}

#define INSTANTIATE(R, F)    \
  template R F<false>(int*); \
  template R F<true>(int*);
INSTANTIATE(int, named_other_ok)
INSTANTIATE(void, mentioned_again_in_branch_ok)
INSTANTIATE(int, FP_typeof_ok)
INSTANTIATE(int, FP_alias_ok)
INSTANTIATE(int, FP_cast_ok)
INSTANTIATE(int, FP_sizeof_ok)
INSTANTIATE(int, FP_alignof_ok)
INSTANTIATE(void, FP_new_ok)
INSTANTIATE(int, FP_template_argument_ok)
INSTANTIATE(int, FP_lambda_body_ok)
INSTANTIATE(int, FP_lambda_capture_ok)
INSTANTIATE(int, FP_lambda_parameter_ok)
INSTANTIATE(int, FP_local_class_ok)
INSTANTIATE(int, FP_type_trait_ok)

} // namespace discarded_branch_mentions
