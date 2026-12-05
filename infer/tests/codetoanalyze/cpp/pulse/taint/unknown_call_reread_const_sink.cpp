/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern void* __infer_taint_source();
extern void __infer_taint_sink(const void*);

namespace unknown_call_reread_const_sink {

struct Holder {
  void* value;
  void refresh(); // no summary
};

// [h.value] is read after the call with no summary, and only read: the sink
// takes it as a const pointer
void sink_after_refresh(Holder& h) {
  h.refresh();
  __infer_taint_sink(h.value);
}

void forward_to_sink(Holder& h) { sink_after_refresh(h); }

void sunk_after_unknown_call_bad() {
  Holder h{__infer_taint_source()};
  sink_after_refresh(h);
}

// the sink requirement also reaches a caller analyzed for its own callers:
// the call may have left the tainted value in place
void sunk_two_calls_down_bad() {
  Holder h{__infer_taint_source()};
  forward_to_sink(h);
}

} // namespace unknown_call_reread_const_sink
