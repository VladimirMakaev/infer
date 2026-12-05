/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <vector>

// Known false positives. A mutable Eigen::Ref over a dynamic row-major matrix
// is a non-owning view of a few machine words: the data pointer, the dimensions
// and the outer stride. Copying it copies those words and never the elements.
// It is still not trivially copyable, because its copy assignment assigns the
// referenced elements and because its Stride member has a user-written copy
// constructor, so forwarding such a view by value is reported as an unnecessary
// intermediate copy. The FP_ rows disappear when the copy is priced by what the
// selected copy constructor actually does. The _bad control, an owning matrix
// in the same shape, must stay reported.

// A stand-in with the layout and special members of Eigen's Ref<Matrix<double,
// -1, -1, RowMajor>>, whose default stride type is OuterStride<-1>.
namespace Eigen {
typedef long Index;
const int Dynamic = -1;
const int RowMajor = 1;

namespace internal {
// stores its value only when it is not known at compile time
template <typename T, int Value>
class variable_if_dynamic {
 public:
  explicit variable_if_dynamic(T) {}
  T value() const { return T(Value); }
};

template <typename T>
class variable_if_dynamic<T, Dynamic> {
 public:
  explicit variable_if_dynamic(T value = 0) : m_value(value) {}
  T value() const { return m_value; }

 private:
  T m_value;
};
} // namespace internal

template <int OuterStrideAtCompileTime_, int InnerStrideAtCompileTime_>
class Stride {
 public:
  enum {
    OuterStrideAtCompileTime = OuterStrideAtCompileTime_,
    InnerStrideAtCompileTime = InnerStrideAtCompileTime_
  };
  Stride()
      : m_outer(OuterStrideAtCompileTime), m_inner(InnerStrideAtCompileTime) {}
  Stride(Index outer, Index inner) : m_outer(outer), m_inner(inner) {}
  // user-written, as in Eigen: it copies the two strides and nothing else
  Stride(const Stride& other)
      : m_outer(other.outer()), m_inner(other.inner()) {}
  Index outer() const { return m_outer.value(); }
  Index inner() const { return m_inner.value(); }

 private:
  internal::variable_if_dynamic<Index, OuterStrideAtCompileTime_> m_outer;
  internal::variable_if_dynamic<Index, InnerStrideAtCompileTime_> m_inner;
};

template <int Value = Dynamic>
class OuterStride : public Stride<Value, 0> {
 public:
  OuterStride() {}
  explicit OuterStride(Index v) : Stride<Value, 0>(v, 0) {}
};

// owning
template <typename Scalar, int Rows, int Cols, int Options>
class Matrix {
 public:
  Matrix(Index rows, Index cols)
      : m_storage(rows * cols), m_rows(rows), m_cols(cols) {}
  Scalar* data() { return m_storage.data(); }
  Index rows() const { return m_rows; }
  Index cols() const { return m_cols; }
  Scalar operator()(Index r, Index c) const {
    return m_storage[r * m_cols + c];
  }

 private:
  std::vector<Scalar> m_storage;
  Index m_rows;
  Index m_cols;
};

template <typename PlainObjectType,
          int Options = 0,
          typename StrideType = OuterStride<>>
class Ref {
 public:
  Ref(PlainObjectType& m) // NOLINT: converting, as in Eigen
      : m_data(m.data()),
        m_rows(m.rows()),
        m_cols(m.cols()),
        m_stride(m.cols(), 0) {}
  Ref(const Ref&) = default;
  Ref& operator=(const Ref& other) {
    for (Index r = 0; r < rows() && r < other.rows(); r++) {
      for (Index c = 0; c < cols() && c < other.cols(); c++) {
        (*this)(r, c) = other(r, c);
      }
    }
    return *this;
  }
  Index rows() const { return m_rows.value(); }
  Index cols() const { return m_cols.value(); }
  double& operator()(Index r, Index c) const {
    return m_data[r * m_stride.outer() + c];
  }

 private:
  double* m_data;
  internal::variable_if_dynamic<Index, Dynamic> m_rows;
  internal::variable_if_dynamic<Index, Dynamic> m_cols;
  // as in Eigen, the view stores the plain Stride its stride type describes
  Stride<StrideType::OuterStrideAtCompileTime,
         StrideType::InnerStrideAtCompileTime>
      m_stride;
};
} // namespace Eigen

namespace eigen_ref_outer_stride_copy {

typedef Eigen::Matrix<double, Eigen::Dynamic, Eigen::Dynamic, Eigen::RowMajor>
    MatrixRM;
typedef Eigen::Ref<MatrixRM> StridedRef;

struct FillImpl {
  virtual ~FillImpl() {}
  virtual void fill_flat_matrix(
      StridedRef m, int r, int c, int nr, int nc) const = 0;
};

// The view and the block coordinates forwarded to an implementation behind a
// pointer.
struct Facade {
  std::unique_ptr<FillImpl> pimpl;
  void FP_forward_view_through_pimpl_ok(
      StridedRef m, int r, int c, int nr, int nc) const {
    pimpl->fill_flat_matrix(m, r, c, nr, nc);
  }
};

// The view forwarded to a member function template, in branches after an early
// return.
struct Blocks {
  bool empty;
  bool symmetric;
  template <int Symmetric>
  void fill_flat(StridedRef m, int r, int c, int nr, int nc) const {
    if (nr > 0 && nc > 0) {
      m(r, c) = Symmetric;
    }
  }
  void FP_forward_view_to_member_template_ok(
      StridedRef m, int r, int c, int nr, int nc) const {
    if (empty) {
      return;
    }
    if (symmetric) {
      fill_flat<1>(m, r, c, nr, nc);
    } else {
      fill_flat<0>(m, r, c, nr, nc);
    }
  }
};

double read_owning_bad(MatrixRM m) { return m(0, 0); }

double forward_owning_matrix_bad(MatrixRM m) { return read_owning_bad(m); }

} // namespace eigen_ref_outer_stride_copy
