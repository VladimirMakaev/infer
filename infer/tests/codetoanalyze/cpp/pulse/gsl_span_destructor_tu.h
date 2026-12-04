/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#pragma once

#include <cstddef>

// gsl::span specializations whose destructors are declared, not defaulted: the
// declaration does not say they do nothing.
namespace gsl_span_destructor_tu {
struct Sets {};
struct Owns {};
struct Elsewhere {};
} // namespace gsl_span_destructor_tu

namespace gsl {
template <class ElementType, std::size_t Extent = static_cast<std::size_t>(-1)>
class span;

template <>
class span<gsl_span_destructor_tu::Sets> {
 public:
  explicit span(int* p) : p_(p) {}
  ~span() noexcept; // defined nowhere in this project; may write *p_

 private:
  int* p_;
};

template <>
class span<gsl_span_destructor_tu::Owns> {
 public:
  explicit span(int* p) : p_(p) {}
  ~span() noexcept; // defined nowhere in this project; may free p_

 private:
  int* p_;
};

template <>
class span<gsl_span_destructor_tu::Elsewhere> {
 public:
  explicit span(int* p) : p_(p) {}
  ~span() noexcept; // defined in gsl_span_destructor_tu_body.cpp

 private:
  int* p_;
};
} // namespace gsl
