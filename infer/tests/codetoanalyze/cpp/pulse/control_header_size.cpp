/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>

namespace control_header_size {

// A message with an ancillary control buffer, and a first-header macro spelled
// like libc's CMSG_FIRSTHDR: null when the buffer cannot hold one header.
struct ControlHeader {
  std::size_t len;
  int level;
  int type;
};

struct Message {
  void* control;
  std::size_t control_len;
};

#define FIRST_HEADER(m)                                   \
  ((std::size_t)(m)->control_len >= sizeof(ControlHeader) \
       ? (ControlHeader*)(m)->control                     \
       : (ControlHeader*)0)

// FP: with the library headers not translated, as in this suite, the body of
// std::array<T, N>::size() is not analyzed and there is no model for it, so
// its result is unknown and the null branch of FIRST_HEADER looks feasible,
// although the buffer always holds a header
int FP_sized_send_ok() {
  std::array<ControlHeader, 1> buf{};
  Message m{};
  m.control = buf.data();
  m.control_len = buf.size() * sizeof(ControlHeader);
  ControlHeader* h = FIRST_HEADER(&m);
  h->level = 1;
  return h->level;
}

int sized_send_sizeof_ok() {
  ControlHeader buf[1] = {};
  Message m{};
  m.control = buf;
  m.control_len = sizeof(buf);
  ControlHeader* h = FIRST_HEADER(&m);
  h->level = 1;
  return h->level;
}

int empty_control_bad() {
  Message m{};
  return FIRST_HEADER(&m)->level;
}

int too_small_control_bad() {
  std::array<char, sizeof(int)> buf{};
  Message m{};
  m.control = buf.data();
  m.control_len = buf.size();
  return FIRST_HEADER(&m)->level;
}

} // namespace control_header_size
