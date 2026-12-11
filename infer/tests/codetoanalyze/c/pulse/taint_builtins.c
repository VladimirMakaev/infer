/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>
#include <string.h>

// Taint sinks on library functions that Infer also knows as builtins, such as
// malloc and free. See .infertaintconfig: the kinds Untrusted, UntrustedFlow,
// MemoryApi, MemoryApiFlow, MemoryApiLog and Validated are used by this file
// only. The *Flow and *Log kinds are data flow only: data flows into builtins
// are not reported, so malloc reports only a TAINT_ERROR (MemoryApi) while
// calloc also reports a SENSITIVE_DATA_FLOW.

size_t untrusted_size(void);
size_t untrusted_flow_size(void);
void* untrusted_pointer(void);
void read_untrusted_size(size_t* size);
size_t validated_size(size_t size);
void log_size(size_t size);

void* malloc_untrusted_size_bad() { return malloc(untrusted_size()); }

void* malloc_read_untrusted_size_bad() {
  size_t size;
  read_untrusted_size(&size);
  return malloc(size);
}

static void* allocate(size_t size) { return malloc(size); }

void* malloc_in_callee_untrusted_size_bad() {
  return allocate(untrusted_size());
}

void free_untrusted_pointer_bad() { free(untrusted_pointer()); }

// a bounds check is not a sanitizer: the size is still tainted
void* malloc_bounds_checked_untrusted_size_bad() {
  size_t size = untrusted_size();
  if (size > 4096) {
    return NULL;
  }
  return malloc(size);
}

void* malloc_validated_size_ok() {
  return malloc(validated_size(untrusted_size()));
}

void* malloc_constant_size_ok() { return malloc(16); }

void* malloc_parameter_size_ok(size_t size) { return malloc(size); }

// calloc and memcpy are not builtins: these were reported already

void* calloc_untrusted_size_bad() { return calloc(untrusted_size(), 1); }

void memcpy_untrusted_size_bad(char* dst, const char* src) {
  memcpy(dst, src, untrusted_size());
}

// a sink on a builtin does not replace a sink of the same kind on another
// procedure: the caller reports the flow into memcpy
static void* copy_then_allocate(char* dst, const char* src, size_t size) {
  memcpy(dst, src, size);
  return malloc(size);
}

void* memcpy_then_malloc_in_callee_bad(char* dst, const char* src) {
  return copy_then_allocate(dst, src, untrusted_size());
}

// nor does it hide the data flow into log_size, reported at the same call for
// the same policy
static void* log_then_allocate(size_t size) {
  log_size(size);
  return malloc(size);
}

void* log_then_malloc_in_callee_bad() {
  return log_then_allocate(untrusted_size());
}

// a data flow from a data-flow-only source into a builtin is not reported
void* malloc_untrusted_flow_size_ok() { return malloc(untrusted_flow_size()); }

void* malloc_in_callee_untrusted_flow_size_ok() {
  return allocate(untrusted_flow_size());
}

// but it is into calloc
void* calloc_untrusted_flow_size_bad() {
  return calloc(untrusted_flow_size(), 1);
}

// free reads only the address it is passed, not the memory there: a tainted
// payload in a trusted allocation does not flow into free
struct record {
  size_t size;
  size_t payload;
};

void free_trusted_pointer_ok() {
  struct record* r = malloc(sizeof(struct record));
  if (r == NULL) {
    return;
  }
  r->payload = untrusted_size();
  free(r);
}

static void release_record(struct record* r) { free(r); }

void free_trusted_pointer_in_callee_ok() {
  struct record* r = malloc(sizeof(struct record));
  if (r == NULL) {
    return;
  }
  r->payload = untrusted_size();
  release_record(r);
}

void free_untrusted_pointer_in_callee_bad() {
  release_record(untrusted_pointer());
}

// A callee's sinks are checked against the caller's state after the call, so
// they also see taint and sanitizers that the callee adds after the sink. Pulse
// summaries do this for every sink: the builtin malloc and the ordinary sink
// memcpy behave the same. Direct calls respect the order.
void mark_untrusted(size_t size);
void approve_size(size_t size);

void* malloc_before_source_ok(size_t size) {
  void* p = malloc(size);
  mark_untrusted(size);
  return p;
}

static void* allocate_then_mark(size_t size) {
  void* p = malloc(size);
  mark_untrusted(size);
  return p;
}

void* FP_malloc_before_source_in_callee_ok(size_t size) {
  return allocate_then_mark(size);
}

void* malloc_before_sanitizer_bad() {
  size_t size = untrusted_size();
  void* p = malloc(size);
  approve_size(size);
  return p;
}

static void* allocate_then_approve(size_t size) {
  void* p = malloc(size);
  approve_size(size);
  return p;
}

void* FN_malloc_before_sanitizer_in_callee_bad() {
  return allocate_then_approve(untrusted_size());
}

static void copy_then_mark(char* dst, const char* src, size_t size) {
  memcpy(dst, src, size);
  mark_untrusted(size);
}

void FP_memcpy_before_source_in_callee_ok(char* dst,
                                          const char* src,
                                          size_t size) {
  copy_then_mark(dst, src, size);
}

static void copy_then_approve(char* dst, const char* src, size_t size) {
  memcpy(dst, src, size);
  approve_size(size);
}

void FN_memcpy_before_sanitizer_in_callee_bad(char* dst, const char* src) {
  copy_then_approve(dst, src, untrusted_size());
}
