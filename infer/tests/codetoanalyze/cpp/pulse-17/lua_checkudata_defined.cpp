/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// When the program has a body for luaL_checkudata, that body is analysed: this
// one-slot stand-in returns the same userdata on every successful call. It is
// alone in this capture, so no other test sees the body.
struct lua_value {
  int* field;
};

struct lua_State {
  lua_value* slot;
};

[[noreturn]] void lua_raise_type_error();

extern "C" void* luaL_checkudata(lua_State* state, int index, const char* name) {
  if (!state->slot) {
    lua_raise_type_error();
  }
  return state->slot;
}

namespace lua_checkudata_defined {
int same_slot_null_field_bad(lua_State* state) {
  auto* first = static_cast<lua_value*>(luaL_checkudata(state, 1, "value"));
  first->field = nullptr;
  auto* second = static_cast<lua_value*>(luaL_checkudata(state, 1, "value"));
  return *second->field;
}

int same_slot_field_ok(lua_State* state) {
  int valid = 42;
  auto* first = static_cast<lua_value*>(luaL_checkudata(state, 1, "value"));
  first->field = &valid;
  auto* second = static_cast<lua_value*>(luaL_checkudata(state, 1, "value"));
  if (second->field == nullptr) {
    return *static_cast<int*>(nullptr);
  }
  return *second->field;
}
} // namespace lua_checkudata_defined
