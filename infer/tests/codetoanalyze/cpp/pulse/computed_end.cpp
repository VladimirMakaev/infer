/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>

// A callee compares a value with that value plus a size. The size being 0 is
// the condition of the path that returns null, so a caller that knows nothing
// about the size only has a latent issue.
namespace computed_end {

const int* first_or_null(const int* begin, std::size_t size) {
  const int* end = begin + size;
  return begin == end ? nullptr : begin;
}

int pointer_end_latent(const int* begin, std::size_t size) {
  return *first_or_null(begin, size);
}

int pointer_end_empty_bad() {
  int x = 0;
  return pointer_end_latent(&x, 0);
}

int pointer_end_nonempty_ok() {
  int x = 0;
  return pointer_end_latent(&x, 1);
}

int* null_if_same(int* p, long start, long count) {
  long stop = start + count;
  return start == stop ? nullptr : p;
}

int integer_end_latent(int* p, long start, long count) {
  return *null_if_same(p, start, count);
}

int integer_end_empty_bad() {
  int x = 0;
  return integer_end_latent(&x, 3, 0);
}

int integer_end_nonempty_ok() {
  int x = 0;
  return integer_end_latent(&x, 3, 1);
}

struct Span {
  const int* data;
  std::size_t size;
  const int* begin() const { return data; }
  const int* end() const { return data + size; }
};

const int* front_or_null(const Span& s) {
  return s.begin() == s.end() ? nullptr : s.begin();
}

int span_end_latent(const Span& s) { return *front_or_null(s); }

int span_empty_bad() {
  int x = 0;
  Span s{&x, 0};
  return span_end_latent(s);
}

int span_nonempty_ok() {
  int x = 0;
  Span s{&x, 1};
  return span_end_latent(s);
}

// the test is in the function that dereferences: manifest
int same_function_empty_bad(const int* begin, std::size_t size) {
  const int* end = begin + size;
  const int* p = begin == end ? nullptr : begin;
  return *p;
}

} // namespace computed_end
