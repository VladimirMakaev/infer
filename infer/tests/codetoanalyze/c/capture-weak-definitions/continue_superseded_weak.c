/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// weak definitions in another file
__attribute__((weak)) int removed_in_recapture(void) { return 1; }

__attribute__((weak)) int downgraded_in_recapture(void) { return 1; }
