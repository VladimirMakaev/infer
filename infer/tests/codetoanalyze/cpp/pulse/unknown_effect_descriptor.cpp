/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <functional>

// A call through a function pointer or a std::function that Pulse cannot
// resolve may write anything reachable from its arguments, including the
// buffers that the calling procedure stored in a descriptor before the call.
// The callers of that procedure must see those buffers as possibly written.

namespace unknown_effect_descriptor {

struct OutDesc {
  void* ptr;
  size_t size;
};

struct Response {
  int status;
  int value;
};

struct Client {
  int (*fill)(void* ctx, OutDesc* desc);
  void* ctx;

  int call(void* out, size_t size) {
    OutDesc desc;
    desc.ptr = out;
    desc.size = size;
    if (fill == nullptr) {
      return -1;
    }
    return fill(ctx, &desc);
  }
};

int read_after_unknown_funptr_member_ok(Client& client) {
  Response rsp;
  if (client.call(&rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int read_other_buffer_after_unknown_funptr_member_bad(Client& client) {
  Response rsp;
  Response other;
  if (client.call(&other, sizeof(other)) != 0) {
    return -1;
  }
  return rsp.status;
}

int fill_through_function(const std::function<int(OutDesc*)>& fill,
                          void* out,
                          size_t size) {
  OutDesc desc;
  desc.ptr = out;
  desc.size = size;
  return fill(&desc);
}

int read_after_unknown_std_function_ok(
    const std::function<int(OutDesc*)>& fill) {
  Response rsp;
  if (fill_through_function(fill, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int read_other_buffer_after_unknown_std_function_bad(
    const std::function<int(OutDesc*)>& fill) {
  Response rsp;
  Response other;
  if (fill_through_function(fill, &other, sizeof(other)) != 0) {
    return -1;
  }
  return rsp.status;
}

// The std::function comes from another translation unit, where it does
// nothing. Pulse cannot tell it from one that fills the buffer, so the read is
// not reported, as when the descriptor is passed to a declared function
// without a body.
const std::function<int(OutDesc*)>& get_fill_nothing_elsewhere();

int FN_read_after_opaque_std_function_fills_nothing_bad() {
  Response rsp;
  if (fill_through_function(get_fill_nothing_elsewhere(), &rsp, sizeof(rsp)) !=
      0) {
    return -1;
  }
  return rsp.status;
}

} // namespace unknown_effect_descriptor
