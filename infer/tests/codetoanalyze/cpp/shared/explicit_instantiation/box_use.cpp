/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "box.h"

namespace extern_template_frontend {

int use_extern_box(const Box<int>& box) { return box.get(); }

int use_no_extern_box(const BoxNoExtern<int>& box) { return box.get(); }

int use_extern_function() { return extern_get<int>(); }

int use_implicit_box(const ImplicitBox<int>& box) { return box.get(); }

} // namespace extern_template_frontend
