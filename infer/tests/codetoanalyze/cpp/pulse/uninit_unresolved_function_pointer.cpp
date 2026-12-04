/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A call through an unresolved function pointer havocs each pointer argument, but unlike a call
// to a declared-only function it does not mark the values reachable from the callee's formals as
// possibly written in the callee's summary. When the caller's buffer reaches the unknown target
// only through a descriptor built inside a helper, callers of the helper still see their buffer
// as uninitialized after the call returns 0, and a read of it is reported; the same read after a
// declared-only function is silent. Neither outcome is known to be right: nothing guarantees that
// the target writes the buffer before returning 0, and a target that does nothing, or fails
// without saying so, leaves it untouched, so the read can be real in both shapes. The two reads
// therefore carry no FP_, FN_, _ok or _bad label, and a change to either outcome must justify the
// write it assumes or denies. The _bad control, which never hands the buffer over, must stay
// reported.

namespace uninit_unresolved_function_pointer {

struct Response {
  int status;
  int value;
};

struct Descriptor {
  void* ptr;
  unsigned long size;
};

typedef int (*FillThroughDescriptor)(void* ctx, Descriptor* d);
int extern_fill_through_descriptor(Descriptor* d);

struct ViaFunctionPointer {
  FillThroughDescriptor fill;
  void* ctx;
  int call(void* out, unsigned long n) {
    Descriptor d;
    d.ptr = out;
    d.size = n;
    if (fill == nullptr) {
      return -1;
    }
    return fill(ctx, &d);
  }
};

struct ViaExternFunction {
  int call(void* out, unsigned long n) {
    Descriptor d;
    d.ptr = out;
    d.size = n;
    return extern_fill_through_descriptor(&d);
  }
};

int read_after_function_pointer_fill(ViaFunctionPointer& h) {
  Response r;
  if (h.call(&r, sizeof r) != 0) {
    return -1;
  }
  return r.status;
}

int read_after_extern_fill(ViaExternFunction& h) {
  Response r;
  if (h.call(&r, sizeof r) != 0) {
    return -1;
  }
  return r.status;
}

int read_buffer_not_handed_over_bad(ViaFunctionPointer& h) {
  Response r;
  Response other;
  if (h.call(&other, sizeof other) != 0) {
    return -1;
  }
  return r.status;
}

} // namespace uninit_unresolved_function_pointer
