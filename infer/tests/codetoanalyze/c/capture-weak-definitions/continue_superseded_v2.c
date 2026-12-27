/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// second version: removed_in_recapture is gone, downgraded_in_recapture is weak
__attribute__((weak)) int downgraded_in_recapture(void) { return 1; }

int unrelated_in_recapture(void) { return 0; }
