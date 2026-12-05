/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdio>
#include <cstdlib>
#include <new>

// Limitation: a sized constructor leaves a null buffer only for a zero count, and
// every use of the buffer below is guarded by that count. The count is unsigned,
// so the constructor's "not more than 0" means 0, but that range is not tracked
// exactly enough to rule out the guarded uses on the null path.

namespace empty_container_count {

template <class T>
struct Array {
  T* elems = nullptr;
  std::size_t count = 0;
  std::size_t cap = 0;
  Array(std::size_t n, const T& v) { resize(n, v); }
  ~Array() { free(elems); }
  void reserve(std::size_t n) {
    if (cap < n) {
      T* p = static_cast<T*>(malloc(n * sizeof(T)));
      if (!p)
        abort();
      elems = p;
      cap = n;
    }
  }
  void resize(std::size_t n, const T& v) {
    reserve(n);
    for (T *e = elems + count, *stop = elems + n; e < stop; ++e)
      new (e) T(v);
    count = n;
  }
  T* data() { return elems; }
  T& operator[](std::size_t i) { return elems[i]; }
};

struct Vec3 {
  float x, y, z;
};

unsigned opaque_count();
std::size_t opaque_size();

void consume(Vec3* p, std::size_t n) {
  if (n != 0)
    p->x = 1;
}

// FP: a fread count <= 0 is not known to be 0, so the null buffer reaches fread
int FP_read_count_then_fill_ok(FILE* f) {
  unsigned nv = 0;
  if (fread(&nv, sizeof(nv), 1, f) != 1)
    return 0;
  Array<Vec3> pts(nv, Vec3{0, 0, 0});
  return fread(pts.data(), sizeof(Vec3), nv, f) == nv;
}

// FP: likewise for an unknown size_t count filled by fread
int FP_unknown_size_then_fill_ok(FILE* f) {
  std::size_t nv = opaque_size();
  Array<Vec3> pts(nv, Vec3{0, 0, 0});
  return fread(pts.data(), sizeof(Vec3), nv, f) == nv;
}

// FP: i != nv is not refuted on the zero-count null-buffer path
float FP_index_loop_up_to_count_ok() {
  unsigned nv = opaque_count();
  Array<Vec3> pts(nv, Vec3{0, 0, 0});
  float sum = 0;
  for (unsigned i = 0; i != nv; ++i)
    sum += pts[i].x;
  return sum;
}

// FP: the callee's n != 0 guard is not refuted on the zero-count path
void FP_guarded_use_in_callee_ok() {
  unsigned nv = opaque_count();
  Array<Vec3> pts(nv, Vec3{0, 0, 0});
  consume(pts.data(), nv);
}

// FP: !(0 < nv) does not make nv == 0, so consume's guard passes with p null
void FP_no_container_ok() {
  unsigned nv = opaque_count();
  Vec3* p = nullptr;
  if (0 < nv)
    p = new Vec3{};
  consume(p, nv);
  delete p;
}

// controls: a use of the buffer of an empty array is a real null dereference
float empty_array_data_bad() {
  Array<Vec3> pts(0, Vec3{1, 2, 3});
  return pts.data()->x;
}

// fread of a positive count into an empty array's null buffer
std::size_t fread_into_empty_array_bad(FILE* f) {
  Array<Vec3> pts(0, Vec3{0, 0, 0});
  return fread(pts.data(), sizeof(Vec3), 1, f);
}

float zero_count_data_bad() {
  unsigned nv = opaque_count();
  Array<Vec3> pts(nv, Vec3{0, 0, 0});
  if (nv == 0)
    return pts.data()->x;
  return 0;
}

} // namespace empty_container_count
