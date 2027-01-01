/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

namespace deadlock_key {

class Hooks {
 public:
  void relock_through_peer_bad();
  void relock_here_bad();
  void released_before_peer_ok();

  void p_then_q_through_peer_bad();
  void p_then_q_bad();
  void q_then_p_bad();

  void a_then_b_bad();
  void b_then_a_bad();
  void a_then_c_bad();
  void c_then_a_bad();

  void relock_x_bad();
  void relock_y_bad();

  void relock_line1_bad();
  void relock_line2_bad();

 private:
  // defined in deadlock_key_peer.cpp
  void relock_in_peer();
  void take_q_in_peer();

  void relock_here();
  void take_x();
  void take_y();
  void take_line1();
  void take_line2();

  std::mutex mu_;
  std::mutex p_;
  std::mutex q_;
  std::mutex a_;
  std::mutex b_;
  std::mutex c_;
  std::mutex x_;
  std::mutex y_;
  std::mutex line1;
  std::mutex line2;
};

// defined in deadlock_key_peer.cpp
void relock_argument_in_peer(std::mutex& m);

} // namespace deadlock_key
