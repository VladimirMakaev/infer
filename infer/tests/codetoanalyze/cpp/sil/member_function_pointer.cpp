/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Which member function a pointer to member names is not exported to Textual,
// so this still imports back (as it did before the frontend recorded it).
struct Callback {
  void run() {}
};

void discard_method_address() { &Callback::run; }
