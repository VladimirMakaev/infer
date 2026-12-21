/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each template below reports in its own instantiation, so the name of the
// instantiation is in the report. A lambda of a function that is not inline has
// internal linkage, but its location is printed in the argument list, which
// tells the units apart already: these names stay as they were. A static
// function is named alike in every unit: its instantiation is named after the
// unit.
namespace template_arg_unit_local_lambda {

template <class T>
int member_function_type_bad() {
  int* p = nullptr;
  return *p;
}

template <auto F>
int member_function_value_bad() {
  int* p = nullptr;
  return *p;
}

template <auto V>
int closure_value_bad() {
  int* p = nullptr;
  return *p;
}

template <int (*F)()>
int static_function_value_bad() {
  int* p = nullptr;
  return *p;
}

static int static_function() { return 0; }

int instantiate() {
  constexpr auto closure = [] { return 0; };
  using Closure = decltype(closure);
  return member_function_type_bad<decltype(&Closure::operator())>() +
         member_function_value_bad<&Closure::operator()>() +
         closure_value_bad<closure>() +
         static_function_value_bad<&static_function>();
}

} // namespace template_arg_unit_local_lambda
