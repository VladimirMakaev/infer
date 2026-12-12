/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace template_arg_collision {

// The frontend names a class template specialization by its template arguments
// and translates an enum argument as int, so Iter<const Byte*> and
// Iter<const int*> share a name. Iter<const Byte*> is only named in a
// declaration, so it is never instantiated and has no definition; the
// definition of Iter<const int*> must still give the shared name its field.
enum class Byte : unsigned char {};

template <class It>
struct Iter {
  It i_;
  It base() const { return i_; }
};

struct Bytes {
  Iter<const Byte*> as_bytes() const;
};

int deref_base(const Iter<const int*>& it) { return *it.base(); }

int deref_null_iter_bad() {
  Iter<const int*> it{nullptr};
  return deref_base(it);
}

int deref_valid_iter_ok() {
  int x = 0;
  Iter<const int*> it{&x};
  return deref_base(it);
}

// control: no other specialization of Plain shares a name with Plain<const
// int*>
template <class It>
struct Plain {
  It i_;
  It base() const { return i_; }
};

int deref_plain_base(const Plain<const int*>& it) { return *it.base(); }

int deref_null_plain_bad() {
  Plain<const int*> it{nullptr};
  return deref_plain_base(it);
}

int deref_valid_plain_ok() {
  int x = 0;
  Plain<const int*> it{&x};
  return deref_plain_base(it);
}

} // namespace template_arg_collision
