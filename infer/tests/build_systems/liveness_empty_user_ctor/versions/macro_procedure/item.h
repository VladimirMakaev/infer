/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct Item {
  Item() {}
  int payload;
};

#define EXTRA_PROCEDURE \
  int extra_procedure(int n) { \
    int extra = n * 5; \
    return 0; \
  }
