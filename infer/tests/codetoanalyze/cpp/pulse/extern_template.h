/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

namespace explicit_instantiation {

template <class T>
struct ExternBox {
  T get() const;
};

extern template struct ExternBox<int>;

template <class T>
struct NoExternBox {
  T get() const;
};

template <class T>
T extern_get();

extern template int extern_get<int>();

template <class T>
struct ImplicitBox {
  T get() const { return 2; }
};

} // namespace explicit_instantiation
