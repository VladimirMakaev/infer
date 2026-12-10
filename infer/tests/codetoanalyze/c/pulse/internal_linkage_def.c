/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// unlike C++, C gives a const variable at file scope external linkage: internal_linkage_use.c,
// captured with this file, reads this object
const int internal_linkage_count = 3;
