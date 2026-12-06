/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// A class with a trivial destructor releases nothing, so it owns nothing; when it also reaches a
// pointer or a reference through its fields, it refers to storage it does not own. Copying such a
// view copies a handle, so advice to avoid the copy saves nothing, even when its copy constructor
// is not trivial. The views below have the special members of matrix views such as Eigen's: a
// stride member whose copy constructor is user-provided, which makes their own defaulted copy
// constructor non-trivial, and a copy assignment that writes the referenced elements.

namespace trivial_view {

struct Stride {
  long outer;
  Stride() : outer(1) {}
  Stride(const Stride& other) : outer(other.outer) {}
};

struct MatRef {
  double* data;
  long size;
  Stride stride;
  MatRef(double* d, long n) : data(d), size(n) {}
  MatRef(const MatRef&) = default;
  MatRef& operator=(const MatRef& other) {
    for (long i = 0; i < size && i < other.size; i++) {
      data[i] = other.data[i];
    }
    return *this;
  }
};

struct Dense {
  double values[9];
};

struct TransposeView {
  const Dense& dense;
  Stride stride;
  explicit TransposeView(const Dense& d) : dense(d) {}
};

struct BlockView : MatRef {
  long start;
  BlockView(double* d, long n, long s) : MatRef(d, n), start(s) {}
};

struct ViewPair {
  MatRef first;
  long tag;
  explicit ViewPair(const MatRef& m) : first(m), tag(0) {}
};

void fill_flat_ok(MatRef m) { m.data[0] = 1.0; }

double read_flat_ok(MatRef m) { return m.data[0]; }

double read_transpose_ok(TransposeView t) { return t.dense.values[1]; }

double read_block_ok(BlockView b) { return b.data[b.start]; }

double read_pair_ok(ViewPair p) { return p.first.data[0]; }

void forward_writing_view_ok(MatRef m) { fill_flat_ok(m); }

double forward_reading_view_ok(MatRef m) { return read_flat_ok(m); }

double forward_reference_view_ok(TransposeView t) { return read_transpose_ok(t); }

double forward_view_through_base_ok(BlockView b) { return read_block_ok(b); }

double forward_view_member_ok(ViewPair p) { return read_pair_ok(p); }

double local_copy_of_view_ok(const MatRef& src) {
  MatRef m = src;
  return m.data[0];
}

double local_copy_of_reference_view_ok(const TransposeView& src) {
  TransposeView t = src;
  return t.dense.values[0];
}

// The destructor releases the elements: the copy constructor copies them.
struct OwningMatrix {
  double* data;
  long size;
  explicit OwningMatrix(long n) : data(new double[n]), size(n) {}
  OwningMatrix(const OwningMatrix& other)
      : data(new double[other.size]), size(other.size) {
    for (long i = 0; i < size; i++) {
      data[i] = other.data[i];
    }
  }
  ~OwningMatrix() { delete[] data; }
};

double read_owning_bad(OwningMatrix m) { return m.data[0]; }

double forward_owning_matrix_bad(OwningMatrix m) { return read_owning_bad(m); }

struct VectorMatrix {
  std::vector<double> values;
  long rows;
};

double read_vector_matrix_bad(VectorMatrix m) { return m.values[0]; }

double forward_vector_matrix_bad(VectorMatrix m) {
  return read_vector_matrix_bad(m);
}

double local_copy_of_vector_matrix_bad(const VectorMatrix& src) {
  VectorMatrix m = src;
  return m.values[0];
}

// Trivially destructible without a pointer: a value, whose copy costs its size.
struct FixedValue {
  double values[16];
  FixedValue() {}
  FixedValue(const FixedValue&) = default;
  FixedValue& operator=(const FixedValue& other) {
    for (int i = 0; i < 16; i++) {
      values[i] = other.values[i];
    }
    return *this;
  }
};

double local_copy_of_fixed_value_bad(const FixedValue& src) {
  FixedValue v = src;
  return v.values[0];
}

// A destructor with an effect: not a view, whatever it points to.
int live_handles;

struct CountedView {
  double* data;
  Stride stride;
  explicit CountedView(double* d) : data(d) { live_handles++; }
  CountedView(const CountedView& other) : data(other.data), stride(other.stride) {
    live_handles++;
  }
  ~CountedView() { live_handles--; }
};

double read_counted_bad(CountedView v) { return v.data[0]; }

double forward_counted_view_bad(CountedView v) { return read_counted_bad(v); }

// Known false negatives: the arena releases the characters, so the destructor is trivial, yet the
// copy constructor copies every character.
struct Arena {
  char* allocate(long n);
};

struct ArenaString {
  Arena* arena;
  char* chars;
  long length;
  ArenaString(Arena* a, char* c, long n) : arena(a), chars(c), length(n) {}
  ArenaString(const ArenaString& other)
      : arena(other.arena),
        chars(other.arena->allocate(other.length)),
        length(other.length) {
    for (long i = 0; i < length; i++) {
      chars[i] = other.chars[i];
    }
  }
};

char FN_read_arena_string_bad(ArenaString s) { return s.chars[0]; }

char FN_forward_arena_string_bad(ArenaString s) {
  return FN_read_arena_string_bad(s);
}

} // namespace trivial_view
