/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* null_source(void) { return 0; }

int uses_null_source_ok(void) { return null_source() == 0; }
