/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>
#include <string.h>

// Taint sinks on malloc and free, which Infer also knows as builtins. See
// .infertaintconfig: the kinds Untrusted, UntrustedFlow, MemoryApi,
// MemoryApiFlow, MemoryApiLog and Validated are used by this file only. The
// *Flow and *Log kinds are data flow only: data flows into builtins are not
// reported, so malloc reports only a TAINT_ERROR (MemoryApi) while calloc also
// reports a SENSITIVE_DATA_FLOW.

size_t untrusted_size(void);
size_t untrusted_flow_size(void);
size_t untrusted_mixed_size(void);
void* untrusted_pointer(void);
void read_untrusted_size(size_t* size);
size_t validated_size(size_t size);
void log_size(size_t size);
void mark_untrusted(size_t size);
void approve_size(size_t size);

void* malloc_untrusted_size_bad() { return malloc(untrusted_size()); }

void* malloc_read_untrusted_size_bad() {
  size_t size;
  read_untrusted_size(&size);
  return malloc(size);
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

// a call through a function pointer that Pulse resolves to malloc is a call to
// malloc too
void* malloc_through_function_pointer_bad() {
  void* (*allocate_fn)(size_t) = malloc;
  return allocate_fn(untrusted_size());
}

// only the sources and sanitizers before the call count
void* malloc_before_source_ok(size_t size) {
  void* p = malloc(size);
  mark_untrusted(size);
  return p;
}

void* malloc_before_sanitizer_bad() {
  size_t size = untrusted_size();
  void* p = malloc(size);
  approve_size(size);
  return p;
}

// a data flow from a data-flow-only source into a builtin is not reported
void* malloc_untrusted_flow_size_ok() { return malloc(untrusted_flow_size()); }

// calloc and memcpy are not builtins: these were reported already
void* calloc_untrusted_size_bad() { return calloc(untrusted_size(), 1); }

void* calloc_untrusted_flow_size_bad() {
  return calloc(untrusted_flow_size(), 1);
}

void memcpy_untrusted_size_bad(char* dst, const char* src) {
  memcpy(dst, src, untrusted_size());
}

// a source of a data-flow-only kind and of an ordinary kind: the data flow into
// memcpy and the taint error into malloc are both reported
void* mixed_kinds_bad(char* dst, const char* src) {
  size_t size = untrusted_mixed_size();
  memcpy(dst, src, size);
  return malloc(size);
}

// A sink on malloc or free is checked at the call only, not through the
// summary of a callee: a caller would check it after the sources and
// sanitizers that the callee adds later too, as for memcpy below.
static void* allocate(size_t size) { return malloc(size); }

void* FN_malloc_in_callee_untrusted_size_bad() {
  return allocate(untrusted_size());
}

void* malloc_in_callee_untrusted_flow_size_ok() {
  return allocate(untrusted_flow_size());
}

static void* allocate_then_mark(size_t size) {
  void* p = malloc(size);
  mark_untrusted(size);
  return p;
}

void* malloc_before_source_in_callee_ok(size_t size) {
  return allocate_then_mark(size);
}

// the sanitizer follows the malloc in the callee
static void* allocate_then_approve(size_t size) {
  void* p = malloc(size);
  approve_size(size);
  return p;
}

void* FN_malloc_before_sanitizer_in_callee_bad() {
  return allocate_then_approve(untrusted_size());
}

// the other sinks of the callee are reported as before
static void* copy_then_allocate(char* dst, const char* src, size_t size) {
  memcpy(dst, src, size);
  return malloc(size);
}

void* memcpy_then_malloc_in_callee_bad(char* dst, const char* src) {
  return copy_then_allocate(dst, src, untrusted_size());
}

void* memcpy_then_malloc_in_callee_flow_size_bad(char* dst, const char* src) {
  return copy_then_allocate(dst, src, untrusted_flow_size());
}

void* mixed_kinds_in_callee_bad(char* dst, const char* src) {
  return copy_then_allocate(dst, src, untrusted_mixed_size());
}

static void* log_then_allocate(size_t size) {
  log_size(size);
  return malloc(size);
}

void* log_then_malloc_in_callee_bad() {
  return log_then_allocate(untrusted_size());
}

// a source that the callee adds after its malloc does not hide the data flow
// into log_size
static void* allocate_mark_then_log(size_t allocated, size_t logged) {
  void* p = malloc(allocated);
  mark_untrusted(allocated);
  log_size(logged);
  return p;
}

void* log_after_malloc_then_source_in_callee_bad() {
  return allocate_mark_then_log(13, untrusted_size());
}

// free reads only the address it is passed, not the memory there, but a sink
// on free, like every sink, also checks the memory reachable from its argument:
// a tainted payload in a trusted allocation is reported
struct record {
  size_t size;
  size_t payload;
};

void FP_free_trusted_pointer_ok() {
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

void FN_free_untrusted_pointer_in_callee_bad() {
  release_record(untrusted_pointer());
}

// sinks on the other builtins are still ignored, also when the program
// declares them
void __infer_assume(int);

void infer_assume_untrusted_ok() { __infer_assume((int)untrusted_size()); }

int builtin_add_overflow_untrusted_ok() {
  int out;
  return __builtin_add_overflow((int)untrusted_size(), 0, &out);
}

// the sinks of a callee on other procedures are checked after the call, so
// they also see the sources and sanitizers that the callee adds after them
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
