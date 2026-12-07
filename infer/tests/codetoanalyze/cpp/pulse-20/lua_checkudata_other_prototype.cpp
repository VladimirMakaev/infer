/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The name of Lua's function with another prototype is another function, which
// may return null. It is alone in this capture, so its declaration is the only
// one the analysis sees.
extern "C" int* luaL_checkudata(int service_id, int key, int flags);

namespace lua_checkudata_other_prototype {
int other_prototype_bad() {
  int* value = luaL_checkudata(1, 2, 3);
  if (value == nullptr) {
    return *static_cast<int*>(nullptr);
  }
  return *value;
}
} // namespace lua_checkudata_other_prototype
