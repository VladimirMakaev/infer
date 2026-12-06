/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// A class with a trivial destructor releases nothing, so it owns nothing; when it also reaches a
// pointer or a reference through its fields, it refers to storage it does not own. Copying such a
// view is cheap when it is small, a copy moves at most eight scalars, and when every copy
// constructor the copy runs is cheap: defaulted, or provided by its class but running a few
// statements, with no loop, recursion, allocation or call the translation unit does not define.
// Copy advice then saves nothing, even when the copy constructor is not trivial. The views below
// have the special members of matrix views such as Eigen's: a stride member whose copy constructor
// is user-provided, which makes their own defaulted copy constructor non-trivial, and a copy
// assignment that writes the referenced elements, so copy assignments of a view are still reported.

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

// The arena releases the characters, so the destructor is trivial, yet the copy constructor
// allocates and copies every character: it keeps the advice, also when the class is inherited or
// held by value.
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

char read_arena_string_bad(ArenaString s) { return s.chars[0]; }

char forward_arena_string_bad(ArenaString s) { return read_arena_string_bad(s); }

struct ArenaSlice : ArenaString {
  long offset;
  ArenaSlice(const ArenaString& s, long o) : ArenaString(s), offset(o) {}
};

char read_arena_slice_bad(ArenaSlice s) { return s.chars[s.offset]; }

struct LabelledView {
  ArenaString label;
  double* data;
  LabelledView(const ArenaString& l, double* d) : label(l), data(d) {}
};

double read_labelled_view_bad(LabelledView v) { return v.data[0]; }

// A copy constructor that copies the pointer, and nothing else, is cheap.
struct Handle {
  const double* target;
  explicit Handle(const double* t) : target(t) {}
  Handle(const Handle& other) : target(other.target) {}
};

double read_handle_ok(Handle h) { return *h.target; }

// Known false positive: a copy constructor defined in another translation unit counts as costly.
struct RemoteHandle {
  const double* target;
  RemoteHandle(const RemoteHandle& other);
};

double FP_read_remote_handle_ok(RemoteHandle h) { return *h.target; }

// A stride template whose copy constructor reads the other stride through an accessor, as
// Eigen's does: cheap once instantiated.
template <int Inner>
struct StaticStride {
  long inner;
  StaticStride() : inner(Inner) {}
  StaticStride(const StaticStride& other) : inner(other.get()) {}
  long get() const { return inner; }
};

struct StaticStrideView {
  const float* data;
  StaticStride<4> stride;
};

float read_static_stride_view_ok(StaticStrideView v) { return v.data[v.stride.get()]; }

float forward_static_stride_view_ok(StaticStrideView v) {
  return read_static_stride_view_ok(v);
}

// A pointer-free member whose copy constructor recomputes a digest in a loop: the defaulted copy
// constructor of the view runs it, so the copy is not cheap.
unsigned recompute(unsigned key) {
  unsigned result = key;
  for (unsigned i = 0; i != 4096; ++i) {
    result ^= result << 13;
    result ^= result >> 17;
    result ^= result << 5;
  }
  return result;
}

struct Index {
  unsigned key, digest;
  explicit Index(unsigned k) : key(k), digest(recompute(k)) {}
  Index(const Index& other) : key(other.key), digest(recompute(other.key)) {}
};

struct ExpensiveView {
  const int* data;
  Index index;
};

unsigned read_expensive_view_bad(ExpensiveView v) { return *v.data + v.index.digest; }

// No loop, but templates unroll the copy constructor into thousands of statements.
template <int N>
unsigned scramble(unsigned x) {
  return scramble<N - 1>(x ^ (x << 13) ^ (x >> 17));
}

template <>
unsigned scramble<0>(unsigned x) {
  return x;
}

struct Fingerprint {
  unsigned value;
  explicit Fingerprint(unsigned v) : value(v) {}
  Fingerprint(const Fingerprint& other) : value(scramble<512>(other.value)) {}
};

struct FingerprintedView {
  const int* data;
  Fingerprint print;
};

int read_fingerprinted_view_bad(FingerprintedView v) { return *v.data + v.print.value; }

// The copy constructor passes a 4 KB table by value: a trivial copy, yet not a cheap one.
struct Table {
  int entries[1024];
};

void audit(Table) {}

struct AuditedView {
  const Table* table;
  AuditedView(const AuditedView& other) : table(other.table) { audit(*other.table); }
};

int read_audited_view_bad(AuditedView v) { return v.table->entries[0]; }

// A copy assignment runs assignment operators, whose cost the view rule does not judge.
struct StridedView {
  double* data;
  Stride stride;
};

struct StridedViewHolder {
  StridedView view;
  void assign_strided_view_bad(StridedView v) { view = v; }
};

// A copy of a view moves at most eight scalars: a pointer, six extents and the stride fit, one
// more extent does not.
struct EightScalarView {
  double* data;
  long extents[6];
  Stride stride;
};

double read_eight_scalar_view_ok(EightScalarView v) { return v.data[v.extents[0]]; }

struct NineScalarView {
  double* data;
  long extents[7];
  Stride stride;
};

double read_nine_scalar_view_bad(NineScalarView v) { return v.data[v.extents[0]]; }

// Trivially destructible and holding a pointer, but a copy moves 1024 inline values.
struct InlineBuffer {
  const int* origin;
  Stride stride;
  int values[1024];
};

int read_inline_buffer_bad(InlineBuffer b, unsigned i) { return b.values[i % 1024]; }

int forward_inline_buffer_bad(InlineBuffer b, unsigned i) {
  return read_inline_buffer_bad(b, i);
}

// A pointer into its own inline array, which the copy constructor copies before re-pointing.
struct SelfIndexedBuffer {
  int values[1024];
  const int* first;
  SelfIndexedBuffer(const SelfIndexedBuffer& other) : first(values) {
    for (int i = 0; i < 1024; ++i) {
      values[i] = other.values[i];
    }
  }
};

int read_self_indexed_buffer_bad(SelfIndexedBuffer b) { return *b.first; }

// Member types repeated at every level: each type is looked at once, not once per occurrence.
template <int N>
struct Layout {
  Layout<N - 1> first, second;
};

template <>
struct Layout<0> {
  int value;
};

struct RepeatedLayout {
  Layout<20> layout;
  RepeatedLayout(const RepeatedLayout&);
};

int read_repeated_layout_bad(RepeatedLayout r) {
  return r.layout.first.first.first.first.first.first.first.first.first.first.first.first
      .first.first.first.first.first.first.first.first.value;
}

} // namespace trivial_view
