/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A non-throwing exception specification is part of the identity a function-type template
// argument gets, so `R(A...)` and `R(A...) noexcept` produce two type names and two type
// environment entries. The outer specialization here holds the inner one by value. When the two
// shared one name, that entry named itself as the type of its own field, the self-referential
// shape that overflowed the stack, and the cycle guard gave up on the procedure. Now the outer
// type's field has the inner type, and the procedure translates as the control below does.
//
// This file needs C++17, where an exception specification is part of the function type and the
// two partial specializations below can be written at all. In C++11 they are one specialization
// and the second is a redefinition, which is why the parameter-axis version of this shape lives
// in cpp/frontend instead.

template <typename Sig>
struct UniqueFn;

template <typename R, typename... A>
struct UniqueFn<R(A...)> {
  int x;
};

template <typename R, typename... A>
struct UniqueFn<R(A...) noexcept> {
  UniqueFn<R(A...)> impl_;
};

struct NoexceptHost {
  UniqueFn<void() noexcept> f;
};

NoexceptHost* zero_init_noexcept_function_type_template_arg_ok() {
  return new NoexceptHost();
}

// The control, in the same standard and the same file: the same arrangement, but the two
// specializations differ in a PARAMETER type, which the signature always kept apart. The pair is
// what makes the case above readable: the difference between them is the exception specification
// and nothing else, and both now translate the same way.
template <typename Sig>
struct SigFn;

template <typename R>
struct SigFn<R(int)> {
  int x;
};

template <typename R>
struct SigFn<R()> {
  SigFn<R(int)> impl_;
};

struct SigHost {
  SigFn<void()> f;
};

SigHost* zero_init_param_function_type_template_arg_ok() {
  return new SigHost();
}
