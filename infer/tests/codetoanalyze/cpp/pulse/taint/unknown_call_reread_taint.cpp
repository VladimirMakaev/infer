/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern void* __infer_taint_source();
extern void __infer_taint_sink(void*);
extern void touch_slot(void** slot); // no summary

namespace unknown_call_reread_taint {

struct Holder {
  void* value;
};

// both callees read [h.value] after their own call to a function with no
// summary, which may also have left it unchanged

void* reread_after_unknown_call(Holder& h) {
  touch_slot(&h.value);
  return h.value;
}

void sink_after_unknown_call(Holder& h) {
  touch_slot(&h.value);
  __infer_taint_sink(h.value);
}

void returned_after_unknown_call_bad() {
  Holder h{__infer_taint_source()};
  __infer_taint_sink(reread_after_unknown_call(h));
}

void sunk_after_unknown_call_bad() {
  Holder h{__infer_taint_source()};
  sink_after_unknown_call(h);
}

void untainted_after_unknown_call_ok() {
  Holder h{nullptr};
  __infer_taint_sink(reread_after_unknown_call(h));
}

} // namespace unknown_call_reread_taint
