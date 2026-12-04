/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <vector>

// A stock mutable Eigen::Ref is a non-owning view: copying it copies a pointer and its dimensions,
// never the elements. It is not trivially copyable, though, because its copy assignment assigns the
// referenced elements, so a by-value Ref forwarded to another by-value parameter used to be
// reported as an unnecessary intermediate copy, and neither remedy the report offered applies
// (Eigen's API is deep-const, so `const Ref&` cannot write through the view). Copy-constructing a
// mutable Ref whose other members are pointers and integers is known to be cheap, so the _ok
// functions report nothing: not the copy, nor the suggestion to take the Ref by const reference.
// The _bad controls stay reported: an owning matrix in the same shape, and a hand-written view with
// the same special members, which shows the decision is by type and not by special-member shape.

// A stand-in with the real special members of Eigen::Ref: a defaulted copy constructor and a
// user-provided copy assignment that assigns the referenced elements.
namespace Eigen {
template <typename Plain>
class Ref {
 public:
  Ref(Plain& m) : data_(m.data()), rows_(m.rows()), cols_(m.cols()) {} // NOLINT: converting
  Ref(const Ref&) = default;
  Ref& operator=(const Ref& other) {
    for (long i = 0; i < rows_ * cols_ && i < other.rows_ * other.cols_; i++) {
      data_[i] = other.data_[i];
    }
    return *this;
  }
  double& operator()(long r, long c) { return data_[r * cols_ + c]; }

 private:
  double* data_;
  long rows_;
  long cols_;
};
} // namespace Eigen

namespace eigen_ref_view_copy {

struct Matrix {
  std::vector<double> values;
  long r;
  long c;
  double* data() { return values.data(); }
  long rows() const { return r; }
  long cols() const { return c; }
};

using MatrixRef = Eigen::Ref<Matrix>;

void fill_block(MatrixRef m) { m(0, 0) = 1.0; }

void forward_ref_to_writing_callee_ok(MatrixRef m) { fill_block(m); }

// Forwarded to a pure virtual through a pimpl.
struct FillImpl {
  virtual ~FillImpl() = default;
  virtual void fill(MatrixRef m) const = 0;
};

struct FillFacade {
  std::unique_ptr<FillImpl> pimpl;
  void forward_ref_to_virtual_ok(MatrixRef m) const { pimpl->fill(m); }
};

double read_coeff_ok(MatrixRef m) { return m(0, 0); }

double forward_ref_to_reading_callee_ok(MatrixRef m) { return read_coeff_ok(m); }

double read_owning_bad(Matrix m) { return m.values.empty() ? 0.0 : m.values[0]; }

double forward_owning_matrix_bad(Matrix m) { return read_owning_bad(m); }

// The same special members on a type with another name.
struct View {
  double* data;
  long n;
  View(double* d, long k) : data(d), n(k) {}
  View(const View&) = default;
  View& operator=(const View& o) {
    for (long i = 0; i < n && i < o.n; i++) {
      data[i] = o.data[i];
    }
    return *this;
  }
};

double read_view_bad(View v) { return v.data[0]; }

double forward_hand_written_view_bad(View v) { return read_view_bad(v); }

} // namespace eigen_ref_view_copy
