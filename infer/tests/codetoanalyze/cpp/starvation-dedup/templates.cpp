/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each instantiation of a class template declares its own fields, so one
// deadlock in the template's code gets one canonical key per instantiation,
// all reported on the same line. They are one root cause and one report.

#include <mutex>

namespace templates {

// One inversion, instantiated twice: one report.
template <class T>
class Box {
 public:
  void put_bad(T v) {
    std::lock_guard<std::mutex> a(a_);
    std::lock_guard<std::mutex> b(b_);
    value_ = v;
  }
  T take_bad() {
    std::lock_guard<std::mutex> b(b_);
    std::lock_guard<std::mutex> a(a_);
    return value_;
  }

 private:
  std::mutex a_;
  std::mutex b_;
  T value_;
};

template class Box<int>;
template class Box<long>;

// The control: an explicit specialization declares its own members on other
// lines, and its inversion is its own. It keeps its own report.
template <>
class Box<char> {
 public:
  void put_bad(char v) {
    std::lock_guard<std::mutex> b(b_);
    std::lock_guard<std::mutex> a(a_);
    value_ = v;
  }
  char take_bad() {
    std::lock_guard<std::mutex> a(a_);
    std::lock_guard<std::mutex> b(b_);
    return value_;
  }

 private:
  std::mutex a_;
  std::mutex b_;
  char value_;
};

// One self deadlock, instantiated twice: one report, of the self kind.
template <class T>
class Counter {
 public:
  void bump_bad() {
    std::lock_guard<std::mutex> l(m_);
    reset();
  }
  void reset() {
    std::lock_guard<std::mutex> l(m_);
    count_ = 0;
  }

 private:
  std::mutex m_;
  T count_;
};

template class Counter<int>;
template class Counter<long>;

// The control: two explicit specializations that a macro expands on one line.
// Each is code of its own with an inversion of its own, at its own column, so
// each keeps its report.
template <class T>
class Twin;

#define TWIN_WITH_INVERSION(T)           \
  template <>                            \
  class Twin<T> {                        \
   public:                               \
    void put_bad() {                     \
      std::lock_guard<std::mutex> a(a_); \
      std::lock_guard<std::mutex> b(b_); \
    }                                    \
    void take_bad() {                    \
      std::lock_guard<std::mutex> b(b_); \
      std::lock_guard<std::mutex> a(a_); \
    }                                    \
                                         \
   private:                              \
    std::mutex a_;                       \
    std::mutex b_;                       \
  };

// clang-format off
TWIN_WITH_INVERSION(short) TWIN_WITH_INVERSION(unsigned)
// clang-format on

void use(Box<char>* box) {
  box->put_bad('x');
  box->take_bad();
}

void use_twins(Twin<short>* small, Twin<unsigned>* large) {
  small->put_bad();
  small->take_bad();
  large->put_bad();
  large->take_bad();
}

} // namespace templates
