/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// An inversion over two globals between private helpers of private_peer.cpp.
// The only public method taking the second order, ba_bad(), is defined in
// private_peer_users.cpp. In private_peer.cpp, ab() has nothing public to be
// compared with: the private helper is never a side of a report, and globals
// lead to no class whose methods would be searched. So the inversion can only
// be reported in private_peer_users.cpp.
class Gate {
 public:
  void ab();
  void ba_bad();

 private:
  void ab_locked();
  void ba_locked();
};
