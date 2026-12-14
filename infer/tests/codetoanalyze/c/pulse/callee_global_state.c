/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee that checks that the state of a global object is set, e.g. that the handle a loader
// object keeps is not null: no caller passes that state in, so the check does not make what
// follows the call latent. Other tests of globals, and of what the caller passes in, still do.

struct handle;

struct telemetry {
  int id;
};

struct handle* g_handle;
static struct handle* s_handle;

struct loader {
  struct handle* handle;
};

struct loader g_loader;
static struct loader s_loader;

int g_loaded_count;

int symbol_missing(struct handle* handle, const char* name);
struct telemetry* make_telemetry(void);

struct telemetry* create_from_global(void) {
  if (g_handle == 0 || symbol_missing(g_handle, "create")) {
    return 0;
  }
  return make_telemetry();
}

struct telemetry* create_from_file_static(void) {
  if (s_handle == 0 || symbol_missing(s_handle, "create")) {
    return 0;
  }
  return make_telemetry();
}

struct telemetry* create_from_loader(struct loader* loader) {
  if (loader->handle == 0 || symbol_missing(loader->handle, "create")) {
    return 0;
  }
  return make_telemetry();
}

struct telemetry* create_from_parameter(struct handle* handle) {
  if (handle == 0 || symbol_missing(handle, "create")) {
    return 0;
  }
  return make_telemetry();
}

struct telemetry* create_if_count(void) {
  if (g_loaded_count <= 0) {
    return 0;
  }
  return make_telemetry();
}

int global_object_tested_in_callee_bad(void) {
  return create_from_loader(&g_loader)->id;
}

int file_static_object_tested_in_callee_bad(void) {
  return create_from_loader(&s_loader)->id;
}

// control: the value of a global variable itself
int global_pointer_tested_in_callee_latent(void) { return create_from_global()->id; }

int file_static_pointer_tested_in_callee_latent(void) {
  return create_from_file_static()->id;
}

// control: the caller decides through its argument
int parameter_tested_in_callee_latent(struct handle* handle) {
  return create_from_parameter(handle)->id;
}

// control: a comparison of a global is not a check that it is set
int global_compared_in_callee_latent(void) { return create_if_count()->id; }
