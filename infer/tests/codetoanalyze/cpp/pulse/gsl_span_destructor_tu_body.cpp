/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include "gsl_span_destructor_tu.h"

gsl::span<gsl_span_destructor_tu::Elsewhere>::~span() noexcept { *p_ = 1; }
