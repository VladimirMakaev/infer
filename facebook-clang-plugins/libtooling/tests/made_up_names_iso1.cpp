/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// made_up_names_iso2.cpp includes the same header from out/iso2/: the made-up
// names in the two outputs must be the same.
#include "out/iso1/made_up_names.h"

int use(WithAnonMember &w) { return w.member.get() + via_template(); }
