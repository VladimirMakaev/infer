/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A getter returns null only after setting an error status out-parameter.
namespace status_out_parameter {

struct Resource {
  int value;
};

Resource* find_resource(int id);
Resource* find_default_resource();

struct OpaqueStatus {
  static OpaqueStatus make(int code) {
    OpaqueStatus status;
    status.code = code;
    return status;
  }
  // defined in another translation unit as `return code != 0;`
  explicit operator bool() const;
  int code = 0;
};

struct Status {
  static Status make(int code) {
    Status status;
    status.code = code;
    return status;
  }
  explicit operator bool() const { return code != 0; }
  int code = 0;
};

template <typename S>
Resource* get_resource(S& status, int id) {
  status = S{};
  Resource* resource = find_resource(id);
  if (resource == nullptr) {
    status = S::make(1);
    return nullptr;
  }
  return resource;
}

// the unknown operator bool is not tied to the status set on the null path
int FP_pinned_status_unknown_ok(OpaqueStatus& status, int id) {
  Resource* resource = get_resource(status, id);
  if (status) {
    return 0;
  }
  return resource->value;
}

int pinned_status_known_ok(Status& status, int id) {
  Resource* resource = get_resource(status, id);
  if (status) {
    return 0;
  }
  return resource->value;
}

Resource* get_resource_status_unset(Status& status, int id) {
  status = Status{};
  Resource* resource = find_resource(id);
  if (resource == nullptr) {
    return nullptr;
  }
  return resource;
}

Resource* get_default_resource_status_unset(Status& status) {
  status = Status{};
  Resource* resource = find_default_resource();
  if (resource == nullptr) {
    return nullptr;
  }
  return resource;
}

int tp_status_unset_ground_bad(Status& status) {
  Resource* resource = get_default_resource_status_unset(status);
  if (status) {
    return 0;
  }
  return resource->value;
}

int tp_status_unset_input_latent_bad(Status& status, int id) {
  Resource* resource = get_resource_status_unset(status, id);
  if (status) {
    return 0;
  }
  return resource->value;
}

} // namespace status_out_parameter
