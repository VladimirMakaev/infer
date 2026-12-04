/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// Copy advice on Eigen::Ref, beside the forwarding shapes in
// eigen_ref_view_copy.cpp. A stock mutable Ref<T> is a non-owning view: a
// pointer, the dimensions and a stride. Eigen's own copy constructors copy
// those and no element, so that copy is not reported. Everything else keeps the
// existing analysis: copy assignment, which writes every referenced element; a
// Ref<const T>, which holds a T of its own that its copy constructor
// default-constructs; a mutable Ref holding any other member or base that is
// not trivially copyable or holds more than integers, as an
// EIGEN_MAPBASE_PLUGIN member or a specialized stride can; and the copies that
// a configured factory returns and that land in a return value. The stub keeps
// the special members of the real types: a stride with a user-written copy
// constructor and a copy assignment that writes elements.

// Copies the metadata that a slot or an address keys in a side table.
void copy_metadata(const void* from, void* to);

// The only instance field is a bitfield.
class SlotHandle {
 public:
  SlotHandle() : m_slot(0) {}
  SlotHandle(const SlotHandle& other) : m_slot(other.m_slot + 1) {
    copy_metadata(&other, this);
  }

 private:
  unsigned m_slot : 31;
};

// No instance field: the side table is keyed by address.
class KeyedByAddress {
 public:
  KeyedByAddress() {}
  KeyedByAddress(const KeyedByAddress& other) { copy_metadata(&other, this); }
};

struct SlotWithEmptyBase : KeyedByAddress {};

namespace Eigen {

enum { RowMajor = 1 };

namespace internal {
// A dimension or a stride: a compile-time constant takes no storage.
template <typename T, int Value>
class variable_if_dynamic {
 public:
  explicit variable_if_dynamic(T) {}
  T value() const { return T(Value); }
};

template <typename T>
class variable_if_dynamic<T, -1> {
 public:
  explicit variable_if_dynamic(T value) : m_value(value) {}
  T value() const { return m_value; }

 private:
  T m_value;
};
} // namespace internal

template <int Outer, int Inner>
class Stride {
 public:
  enum { OuterStrideAtCompileTime = Outer, InnerStrideAtCompileTime = Inner };
  Stride(long outer, long inner) : m_outer(outer), m_inner(inner) {}
  Stride(const Stride& other)
      : m_outer(other.m_outer), m_inner(other.m_inner) {}
  long outer() const { return m_outer.value(); }

 private:
  internal::variable_if_dynamic<long, Outer> m_outer;
  internal::variable_if_dynamic<long, Inner> m_inner;
};

template <int Outer = -1>
class OuterStride : public Stride<Outer, 0> {
 public:
  explicit OuterStride(long outer) : Stride<Outer, 0>(outer, 0) {}
};

// Fixed size: the elements are stored inline, and default construction
// constructs each one.
template <typename ScalarT, int Rows, int Cols, int Options = 0>
class Matrix {
 public:
  using Scalar = ScalarT;
  Scalar* data() { return m_data; }
  const Scalar* data() const { return m_data; }
  long rows() const { return Rows; }
  long cols() const { return Cols; }

 private:
  Scalar m_data[Rows * Cols];
};

// Dynamic size: owning, so copying allocates and copies every element.
template <typename ScalarT, int Options>
class Matrix<ScalarT, -1, -1, Options> {
 public:
  using Scalar = ScalarT;
  Matrix() : m_data(nullptr), m_rows(0), m_cols(0) {}
  Matrix(const Matrix& other)
      : m_data(new Scalar[other.m_rows * other.m_cols]),
        m_rows(other.m_rows),
        m_cols(other.m_cols) {
    for (long i = 0; i < m_rows * m_cols; i++) {
      m_data[i] = other.m_data[i];
    }
  }
  ~Matrix() { delete[] m_data; }
  Scalar* data() { return m_data; }
  const Scalar* data() const { return m_data; }
  long rows() const { return m_rows; }
  long cols() const { return m_cols; }
  Scalar& operator()(long r, long c) { return m_data[r * m_cols + c]; }
  const Scalar& operator()(long r, long c) const {
    return m_data[r * m_cols + c];
  }

 private:
  Scalar* m_data;
  long m_rows;
  long m_cols;
};

// Stands for what EIGEN_MAPBASE_PLUGIN adds to every view: nothing, except
// for views of the scalar types below.
template <typename Scalar>
struct MapBasePlugin {};

template <>
struct MapBasePlugin<float> {
  std::vector<int> metadata;
};

template <>
struct MapBasePlugin<int> {
  SlotHandle metadata;
};

template <>
struct MapBasePlugin<short> {
  SlotWithEmptyBase metadata;
};

template <>
struct MapBasePlugin<unsigned> : KeyedByAddress {};

// The base of every view. Its copy assignment writes the elements.
template <typename Scalar>
class MapBase : public MapBasePlugin<Scalar> {
 public:
  MapBase(Scalar* data, long rows, long cols)
      : m_data(data), m_rows(rows), m_cols(cols) {}
  MapBase(const MapBase&) = default;
  MapBase& operator=(const MapBase& other) {
    for (long i = 0; i < m_rows.value() * m_cols.value(); i++) {
      m_data[i] = other.m_data[i];
    }
    return *this;
  }

 protected:
  Scalar* m_data;
  internal::variable_if_dynamic<long, -1> m_rows;
  internal::variable_if_dynamic<long, -1> m_cols;
};

template <typename PlainObjectType,
          int Options = 0,
          typename StrideType = OuterStride<>>
class Ref : public MapBase<typename PlainObjectType::Scalar> {
  using Base = MapBase<typename PlainObjectType::Scalar>;

 public:
  using Scalar = typename PlainObjectType::Scalar;
  Ref(PlainObjectType& m)
      : Base(m.data(), m.rows(), m.cols()), m_stride(m.cols(), 1) {}
  Ref(const Ref&) = default;
  Ref& operator=(const Ref& other) {
    Base::operator=(other);
    return *this;
  }
  long rows() const { return this->m_rows.value(); }
  Scalar& operator()(long r, long c) {
    return this->m_data[r * m_stride.outer() + c];
  }
  const Scalar& operator()(long r, long c) const {
    return this->m_data[r * m_stride.outer() + c];
  }

 private:
  Stride<StrideType::OuterStrideAtCompileTime,
         StrideType::InnerStrideAtCompileTime>
      m_stride;
};

template <typename PlainObjectType, int Options, typename StrideType>
class Ref<const PlainObjectType, Options, StrideType> {
 public:
  using Scalar = typename PlainObjectType::Scalar;
  Ref(const PlainObjectType& m)
      : m_data(m.data()),
        m_rows(m.rows()),
        m_cols(m.cols()),
        m_stride(m.cols()) {}
  // Like Eigen's: the copy shares the referenced elements and
  // default-constructs m_object.
  Ref(const Ref& other)
      : m_data(other.m_data),
        m_rows(other.m_rows),
        m_cols(other.m_cols),
        m_stride(other.m_stride) {}
  long rows() const { return m_rows; }
  const Scalar& operator()(long r, long c) const {
    return m_data[r * m_stride.outer() + c];
  }

 private:
  const Scalar* m_data;
  long m_rows;
  long m_cols;
  StrideType m_stride;
  PlainObjectType m_object;
};

// Copying this stride copies the metadata of its slot.
template <>
class Stride<37, 1> {
 public:
  Stride(long, long) {}
  long outer() const { return 37; }

 private:
  SlotHandle metadata;
};

} // namespace Eigen

namespace eigen_ref {

using MatRM = Eigen::Matrix<double, -1, -1, Eigen::RowMajor>;

// A by-value Ref forwarded by value to a template member that writes a fixed
// block through it.
template <int R, int C>
struct Filler {
  void fill_flat(Eigen::Ref<MatRM> m, int r, int c) const {
    for (int i = 0; i < R; i++) {
      for (int j = 0; j < C; j++) {
        m(r + i, c + j) = 1.0;
      }
    }
  }
  void forward_to_writing_template_ok(Eigen::Ref<MatRM> m, int r, int c) const {
    fill_flat(m, r, c);
  }
};

void instantiate_filler(MatRM& out) {
  Filler<2, 2> f;
  f.forward_to_writing_template_ok(out, 0, 0);
}

using StridedRef = Eigen::Ref<MatRM, 1, Eigen::OuterStride<8>>;

double read_strided_coeff(StridedRef m) { return m(0, 0); }

double forward_strided_view_ok(StridedRef m) { return read_strided_coeff(m); }

// Known false positive: assigning one view to another writes every referenced
// element, which is how the destination matrix is updated, and the suggested
// move assignment would have to do the same. Only constructing a copy is
// exempt.
struct ViewHolder {
  Eigen::Ref<MatRM> view;
  explicit ViewHolder(MatRM& m) : view(m) {}
  void FP_assign_view_to_field_ok(Eigen::Ref<MatRM> source) { view = source; }
};

// The plugin member is copied with the view, at whatever cost it has.
using PluginView = Eigen::Ref<Eigen::Matrix<float, -1, -1>>;

float read_plugin_view(PluginView m) { return m(0, 0); }

float forward_view_with_plugin_member_bad(PluginView m) {
  return read_plugin_view(m);
}

// Holding only integers does not make a member cheap to copy: these copy
// constructors copy the metadata that a bitfield slot or an address keys.
using SlotView = Eigen::Ref<Eigen::Matrix<int, -1, -1>>;

long read_slot_view(SlotView m) { return m.rows(); }

long forward_view_with_slot_member_bad(SlotView m) { return read_slot_view(m); }

using KeyedMemberView = Eigen::Ref<Eigen::Matrix<short, -1, -1>>;

long read_keyed_member_view(KeyedMemberView m) { return m.rows(); }

long forward_view_with_keyed_member_bad(KeyedMemberView m) {
  return read_keyed_member_view(m);
}

using KeyedBaseView = Eigen::Ref<Eigen::Matrix<unsigned, -1, -1>>;

long read_keyed_base_view(KeyedBaseView m) { return m.rows(); }

long forward_view_with_keyed_base_bad(KeyedBaseView m) {
  return read_keyed_base_view(m);
}

// Borrowing the view copies nothing.
long read_slot_view_by_reference(const SlotView& m) { return m.rows(); }

long forward_slot_view_by_reference_ok(const SlotView& m) {
  return read_slot_view_by_reference(m);
}

// A view of this shape stores the Stride<37, 1> specialized above.
struct DependentStride {
  enum { OuterStrideAtCompileTime = 37, InnerStrideAtCompileTime = 1 };
};

using SpecializedStrideView = Eigen::Ref<MatRM, 0, DependentStride>;

long read_specialized_stride_view(SpecializedStrideView m) { return m.rows(); }

long forward_view_with_specialized_stride_bad(SpecializedStrideView m) {
  return read_specialized_stride_view(m);
}

// The factory is configured as returning a copy (.inferconfig): it copies the
// coefficients into scratch storage that the returned view shows.
struct Stage {
  MatRM values;
  MatRM scratch;
};

// The copy of a Ref<const T> default-constructs the T it holds: here sixteen
// allocations, which binding a const reference avoids.
struct HeapScalar {
  std::vector<int> value;
  HeapScalar() : value(1) {}
};

using HeapView = Eigen::Ref<const Eigen::Matrix<HeapScalar, 4, 4>>;

long read_heap_view(HeapView m) { return m.rows(); }

long forward_allocating_const_view_bad(HeapView m) { return read_heap_view(m); }

long read_heap_view_by_reference(const HeapView& m) { return m.rows(); }

long forward_const_view_by_reference_ok(const HeapView& m) {
  return read_heap_view_by_reference(m);
}

// Over a dynamic-size matrix the held T allocates nothing, but the rule does
// not look at T. Eigen documents const Ref<const T>& for read-only parameters,
// which is what the advice asks for.
double read_const_coeff(Eigen::Ref<const MatRM> m) { return m(0, 0); }

double forward_const_view_of_dynamic_matrix_bad(Eigen::Ref<const MatRM> m) {
  return read_const_coeff(m);
}

// Copying the owning matrix allocates and copies every element: moving it or
// taking it by const & avoids both.
double read_owning(MatRM m) { return m(0, 0); }

double forward_owning_matrix_bad(MatRM m) { return read_owning(m); }

int read_vector(std::vector<int> v) { return v.empty() ? 0 : v[0]; }

int forward_vector_bad(std::vector<int> v) { return read_vector(v); }

} // namespace eigen_ref

namespace ns {
Eigen::Ref<eigen_ref::MatRM> creates_copy(eigen_ref::Stage& input) {
  input.scratch = input.values;
  return input.scratch;
}
} // namespace ns

namespace eigen_ref {

double read_view_from_copying_factory_bad(Stage input) {
  auto view = ns::creates_copy(input);
  return view(0, 0);
}

} // namespace eigen_ref

// Owning types whose names only resemble Eigen::Ref keep the advice: the model
// matches the canonical name, from the root, and nothing else.
namespace not_eigen {
template <typename PlainObjectType>
class Ref : public PlainObjectType {
 public:
  Ref(const PlainObjectType& m) : PlainObjectType(m) {}
};
} // namespace not_eigen

namespace wrapper {
namespace Eigen {
template <typename PlainObjectType>
class Ref : public PlainObjectType {
 public:
  Ref(const PlainObjectType& m) : PlainObjectType(m) {}
};
} // namespace Eigen
} // namespace wrapper

namespace Eigen {
template <typename PlainObjectType>
class RefCopy : public PlainObjectType {
 public:
  RefCopy(const PlainObjectType& m) : PlainObjectType(m) {}
};
} // namespace Eigen

namespace eigen_ref {

double read_other_namespace(not_eigen::Ref<MatRM> m) { return m(0, 0); }

double forward_other_namespace_ref_bad(not_eigen::Ref<MatRM> m) {
  return read_other_namespace(m);
}

double read_nested_namespace(wrapper::Eigen::Ref<MatRM> m) { return m(0, 0); }

double forward_nested_namespace_ref_bad(wrapper::Eigen::Ref<MatRM> m) {
  return read_nested_namespace(m);
}

double read_similar_name(Eigen::RefCopy<MatRM> m) { return m(0, 0); }

double forward_similar_name_bad(Eigen::RefCopy<MatRM> m) {
  return read_similar_name(m);
}

} // namespace eigen_ref
