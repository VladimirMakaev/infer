/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

namespace extern_template_frontend {

template <class T>
struct PairedBox {
  T get() const;
};

extern template struct PairedBox<int>;

} // namespace extern_template_frontend
