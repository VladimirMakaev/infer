/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#ifdef PROVIDE_DEFINITION
int* header_null_source(void) { return 0; }
#else
int* header_null_source(void);
#endif
