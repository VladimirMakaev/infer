/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>

// Lookups in a constant table held in a std::array. The array's members live in a system header;
// unless their code is translated, begin() and end() are unknown calls and the loop below can
// exit before its first iteration, so a lookup of a key the table holds returns null.
namespace std_array_lookup {

struct Camera {
  unsigned id;
  int value;
};

const std::array<Camera, 3> kCameras = {{{1, 10}, {2, 20}, {3, 30}}};

const Camera* find_camera(unsigned id) {
  for (const auto& camera : kCameras) {
    if (camera.id == id) {
      return &camera;
    }
  }
  return nullptr;
}

// The elements read through the iterator are not the values the initializer wrote, so the path
// that goes through every element and returns null depends on them: it stays latent.
int present_key_ok() { return find_camera(2)->value; }

// The tests see a suppressed latent issue here: the address of the array inside the std::array is
// not known to be non-null, so testing the first element's address against null can succeed.
int checked_lookup_ok(unsigned id) {
  const Camera* camera = find_camera(id);
  return camera == nullptr ? 0 : camera->value;
}

// The key is in no element, but for the same reason that path stays latent.
int FN_absent_key_bad() { return find_camera(99)->value; }

const Camera* find_camera_by_index(unsigned id) {
  for (std::size_t i = 0; i < kCameras.size(); ++i) {
    if (kCameras[i].id == id) {
      return &kCameras[i];
    }
  }
  return nullptr;
}

int index_present_key_ok() { return find_camera_by_index(2)->value; }

int index_absent_key_bad() { return find_camera_by_index(99)->value; }

const std::array<Camera, 0> kNoCameras = {};

const Camera* find_no_camera(unsigned id) {
  for (const auto& camera : kNoCameras) {
    if (camera.id == id) {
      return &camera;
    }
  }
  return nullptr;
}

int empty_array_bad() { return find_no_camera(2)->value; }

// The same table as a raw array.
const Camera kRawCameras[] = {{1, 10}, {2, 20}, {3, 30}};

const Camera* find_raw_camera(unsigned id) {
  for (const auto& camera : kRawCameras) {
    if (camera.id == id) {
      return &camera;
    }
  }
  return nullptr;
}

int raw_present_key_ok() { return find_raw_camera(2)->value; }

int raw_checked_lookup_ok(unsigned id) {
  const Camera* camera = find_raw_camera(id);
  return camera == nullptr ? 0 : camera->value;
}

// As FN_absent_key_bad.
int FN_raw_absent_key_bad() { return find_raw_camera(99)->value; }

int null_camera_bad() {
  const Camera* camera = nullptr;
  return camera->value;
}

#if __cplusplus >= 201703L
inline constexpr std::array<Camera, 3> kConstexprCameras{{{1, 10}, {2, 20}, {3, 30}}};

constexpr const Camera* constexpr_find_camera(unsigned id) {
  for (const auto& camera : kConstexprCameras) {
    if (camera.id == id) {
      return &camera;
    }
  }
  return nullptr;
}

static_assert(constexpr_find_camera(2) != nullptr);

int constexpr_present_key_ok() { return constexpr_find_camera(2)->value; }

int constexpr_local_present_key_ok() {
  constexpr const Camera* camera = constexpr_find_camera(2);
  return camera->value;
}
#endif

} // namespace std_array_lookup
