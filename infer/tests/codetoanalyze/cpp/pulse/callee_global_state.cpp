/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee that checks that the state of a global object is set, e.g. that the handle a loader
// object keeps is not null: no caller passes that state in, so the check does not make what
// follows the call latent. Other tests of globals, and of what the caller passes in, still do.
namespace callee_global_state {

struct Handle {};

struct Telemetry {
  int id;
};

Handle* g_handle; // set by library initialization elsewhere
int g_loaded_count;
int g_mode;

bool symbol_missing(Handle* handle, const char* name);
Telemetry* make_telemetry();
Handle* unknown_handle();

Telemetry* create_from_global() {
  if (g_handle == nullptr || symbol_missing(g_handle, "create")) {
    return nullptr;
  }
  return make_telemetry();
}

Telemetry* create_from_unknown() {
  Handle* handle = unknown_handle();
  if (handle == nullptr || symbol_missing(handle, "create")) {
    return nullptr;
  }
  return make_telemetry();
}

Telemetry* create_from_parameter(Handle* handle) {
  if (handle == nullptr || symbol_missing(handle, "create")) {
    return nullptr;
  }
  return make_telemetry();
}

// control: the value of a global variable itself, e.g. a descriptor pointer
int global_pointer_tested_in_callee_latent() { return create_from_global()->id; }

// control: the same test on the result of an unknown call
int unknown_tested_in_callee_bad() { return create_from_unknown()->id; }

// control: the caller decides through its argument
int parameter_tested_in_callee_latent(Handle* handle) {
  return create_from_parameter(handle)->id;
}

int call_parameter_tested_with_handle_bad() {
  Handle handle;
  return parameter_tested_in_callee_latent(&handle);
}

Telemetry* create_if_loaded() {
  if (g_handle == nullptr) {
    return nullptr;
  }
  return make_telemetry();
}

// the global was set earlier in this function: the callee's null branch cannot happen
int global_set_then_tested_in_callee_ok() {
  static Handle handle;
  g_handle = &handle;
  return create_if_loaded()->id;
}

Telemetry* create_if_count() {
  if (g_loaded_count <= 0) {
    return nullptr;
  }
  return make_telemetry();
}

// control: a comparison of a global is not a check that it is set
int global_compared_in_callee_latent() { return create_if_count()->id; }

Telemetry* create_unless_mode() {
  if (g_mode == 2) {
    return nullptr;
  }
  return make_telemetry();
}

// control: neither is an equality
int global_equal_in_callee_latent() { return create_unless_mode()->id; }

Telemetry* create_above(int limit) {
  if (g_loaded_count <= limit) {
    return nullptr;
  }
  return make_telemetry();
}

// control: the condition also involves the caller's argument
int global_compared_to_parameter_latent(int limit) {
  return create_above(limit)->id;
}

// a function-local static has static storage too: no caller passes it in
struct Registry {
  Handle* handle;
};

Registry& registry() {
  static Registry instance;
  return instance;
}

Telemetry* create_from_singleton() {
  Handle* handle = registry().handle;
  if (handle == nullptr || symbol_missing(handle, "create")) {
    return nullptr;
  }
  return make_telemetry();
}

int singleton_tested_in_callee_bad() { return create_from_singleton()->id; }

struct Loader {
  Handle* handle;
  Telemetry* create() {
    if (handle == nullptr || symbol_missing(handle, "create")) {
      return nullptr;
    }
    return make_telemetry();
  }
};

// control: the object is the caller's parameter
int member_through_parameter_latent(Loader& loader) {
  return loader.create()->id;
}

Loader g_loader;

int member_of_global_bad() { return g_loader.create()->id; }

} // namespace callee_global_state
