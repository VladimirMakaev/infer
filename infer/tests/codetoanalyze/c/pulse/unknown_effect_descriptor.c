/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <stddef.h>
#include <stdlib.h>

// A call through a function pointer that Pulse cannot resolve may write
// anything reachable from its arguments, as a declared function without a body
// may, including the buffers that the calling procedure stored in a descriptor
// before the call. The callers of that procedure must see those buffers as
// possibly written too, also when the call is made by a helper.

struct out_desc {
  void* ptr;
  size_t size;
};

struct response {
  int status;
  int value;
};

typedef int (*fill_fn)(void* ctx, struct out_desc* desc);

struct filler {
  fill_fn fill;
  void* ctx;
};

int fill_through_desc(struct filler* f, void* out, size_t size) {
  struct out_desc desc;
  desc.ptr = out;
  desc.size = size;
  return f->fill(f->ctx, &desc);
}

int read_after_unknown_funptr_fills_desc_ok(struct filler* f) {
  struct response rsp;
  if (fill_through_desc(f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int fill_through_desc_nested(struct filler* f, void* out, size_t size) {
  return fill_through_desc(f, out, size);
}

int read_after_unknown_funptr_fills_desc_nested_ok(struct filler* f) {
  struct response rsp;
  if (fill_through_desc_nested(f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int read_other_buffer_after_unknown_funptr_bad(struct filler* f) {
  struct response rsp;
  struct response other;
  if (fill_through_desc(f, &other, sizeof(other)) != 0) {
    return -1;
  }
  return rsp.status;
}

// The function pointer comes from another translation unit, where it does
// nothing. Pulse cannot tell it from one that fills the buffer, so the read is
// not reported, as when the same descriptor is passed to a declared function
// without a body (read_after_extern_fills_desc_ok).
fill_fn get_fill_nothing_elsewhere(void);

int FN_read_after_opaque_funptr_fills_nothing_bad(void) {
  struct filler f = {.fill = get_fill_nothing_elsewhere(), .ctx = NULL};
  struct response rsp;
  if (fill_through_desc(&f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int fill_direct(int (*fill)(void* ctx, void* out), void* ctx, void* out) {
  return fill(ctx, out);
}

int read_after_unknown_funptr_fills_direct_ok(int (*fill)(void*, void*),
                                              void* ctx) {
  struct response rsp;
  if (fill_direct(fill, ctx, &rsp) != 0) {
    return -1;
  }
  return rsp.status;
}

int read_after_unknown_funptr_fills_local_desc_ok(struct filler* f) {
  struct response rsp;
  struct out_desc desc;
  desc.ptr = &rsp;
  desc.size = sizeof(rsp);
  if (f->fill(f->ctx, &desc) != 0) {
    return -1;
  }
  return rsp.status;
}

// the function pointer is known: its own effects apply, not unknown ones
int fill_nothing(void* ctx, struct out_desc* desc) { return 0; }

int read_after_known_funptr_fills_nothing_bad() {
  struct filler f = {.fill = &fill_nothing, .ctx = NULL};
  struct response rsp;
  if (fill_through_desc(&f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int fill_status(void* ctx, struct out_desc* desc) {
  ((struct response*)desc->ptr)->status = 0;
  return 0;
}

int read_after_known_funptr_fills_status_ok() {
  struct filler f = {.fill = &fill_status, .ctx = NULL};
  struct response rsp;
  if (fill_through_desc(&f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int read_value_after_known_funptr_fills_status_bad() {
  struct filler f = {.fill = &fill_status, .ctx = NULL};
  struct response rsp;
  if (fill_through_desc(&f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.value;
}

int extern_fill(struct out_desc* desc);

int fill_through_desc_extern(void* out, size_t size) {
  struct out_desc desc;
  desc.ptr = out;
  desc.size = size;
  return extern_fill(&desc);
}

int read_after_extern_fills_desc_ok() {
  struct response rsp;
  if (fill_through_desc_extern(&rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

// a declared function reached through a wrapper: what is reported is unchanged
int extern_fill_wrapper(struct out_desc* desc) { return extern_fill(desc); }

int fill_through_desc_extern_wrapper(void* out, size_t size) {
  struct out_desc desc;
  desc.ptr = out;
  desc.size = size;
  return extern_fill_wrapper(&desc);
}

int read_after_extern_wrapper_bad() {
  struct response rsp;
  if (fill_through_desc_extern_wrapper(&rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

// a request and a response handed to an object through an array of
// descriptors, by a helper that takes the object by value
struct in_desc {
  const void* ptr;
  size_t size;
};

union invoke_arg {
  struct in_desc in;
  struct out_desc out;
};

struct invoker {
  int (*invoke)(void* ctx,
                unsigned op,
                union invoke_arg* args,
                unsigned counts);
  void* ctx;
};

static inline int object_invoke(struct invoker o,
                                unsigned op,
                                union invoke_arg* args,
                                unsigned counts) {
  return o.invoke(o.ctx, op, args, counts);
}

int handle_request(struct invoker app,
                   const void* req,
                   size_t req_len,
                   void* rsp,
                   size_t rsp_len,
                   size_t* rsp_written) {
  union invoke_arg args[2];
  args[0].in.ptr = req;
  args[0].in.size = req_len;
  args[1].out.ptr = rsp;
  args[1].out.size = rsp_len;
  int ret = object_invoke(app, 1, args, 0x11);
  *rsp_written = args[1].out.size;
  return ret;
}

int send_command(struct invoker app,
                 const void* req,
                 size_t req_len,
                 void* rsp,
                 size_t rsp_len) {
  size_t written;
  int ret = handle_request(app, req, req_len, rsp, rsp_len, &written);
  if (ret != 0) {
    return ret;
  }
  if (written != rsp_len) {
    return -1;
  }
  return 0;
}

int read_response_after_command_ok(struct invoker app) {
  int req = 7;
  struct response rsp;
  if (send_command(app, &req, sizeof(req), &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return rsp.status;
}

int read_unsent_buffer_after_command_bad(struct invoker app) {
  int req = 7;
  struct response rsp;
  struct response other;
  if (send_command(app, &req, sizeof(req), &other, sizeof(other)) != 0) {
    return -1;
  }
  return rsp.status;
}

struct int_ptr_holder {
  int* p;
};

int null_not_passed_to_unknown_funptr_bad(struct filler* f) {
  struct int_ptr_holder h = {.p = NULL};
  struct response rsp;
  if (fill_through_desc(f, &rsp, sizeof(rsp)) != 0) {
    return -1;
  }
  return *h.p;
}

// memory handed over to unknown code through a descriptor
struct ptr_desc {
  int* p;
};

typedef void (*register_fn)(struct ptr_desc* desc);

void store_and_register(register_fn reg, int* p) {
  struct ptr_desc desc;
  desc.p = p;
  reg(&desc);
}

void malloc_registered_through_unknown_funptr_ok(register_fn reg) {
  int* p = malloc(sizeof(int));
  store_and_register(reg, p);
}

// as for FN_read_after_opaque_funptr_fills_nothing_bad: the function pointer
// from elsewhere may keep the memory, as a declared function without a body may
register_fn get_register_nothing_elsewhere(void);

void FN_malloc_registered_through_opaque_funptr_doing_nothing_leak_bad(void) {
  int* p = malloc(sizeof(int));
  store_and_register(get_register_nothing_elsewhere(), p);
}

void store_other_and_register(register_fn reg, int* p, int* other) {
  struct ptr_desc desc;
  desc.p = other;
  reg(&desc);
}

void malloc_not_registered_through_unknown_funptr_leak_bad(register_fn reg,
                                                           int* other) {
  int* p = malloc(sizeof(int));
  store_other_and_register(reg, p, other);
}

int use_after_free_after_register_through_unknown_funptr_bad(
    register_fn reg) {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return 0;
  }
  store_and_register(reg, p);
  free(p);
  return *p;
}

// the callee replaces the stored pointer before calling the function pointer
void reset_and_register(register_fn reg, struct ptr_desc* desc) {
  desc->p = NULL;
  reg(desc);
}

void store_reset_and_register(register_fn reg, int* p) {
  struct ptr_desc desc;
  desc.p = p;
  reset_and_register(reg, &desc);
}

void malloc_unlinked_before_funptr_call_in_callee_leak_bad(register_fn reg) {
  int* p = malloc(sizeof(int));
  store_reset_and_register(reg, p);
}

// a declared function reached through a wrapper: what is reported is unchanged
void extern_register(struct ptr_desc* desc);

void register_wrapper(struct ptr_desc* desc) { extern_register(desc); }

void store_and_register_wrapper(int* p) {
  struct ptr_desc desc;
  desc.p = p;
  register_wrapper(&desc);
}

void malloc_through_extern_wrapper_leak_bad() {
  int* p = malloc(sizeof(int));
  store_and_register_wrapper(p);
}

void reset_and_register_extern(struct ptr_desc* desc) {
  desc->p = NULL;
  extern_register(desc);
}

void store_reset_and_register_extern(int* p) {
  struct ptr_desc desc;
  desc.p = p;
  reset_and_register_extern(&desc);
}

void malloc_unlinked_before_extern_call_in_callee_leak_bad() {
  int* p = malloc(sizeof(int));
  store_reset_and_register_extern(p);
}
