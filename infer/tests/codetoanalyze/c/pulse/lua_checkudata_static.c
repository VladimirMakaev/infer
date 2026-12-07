/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

typedef struct lua_State lua_State;

// A file-local function that only shares Lua's name and signature, and
// returns null.
static void* luaL_checkudata(lua_State* state, int index, const char* name) {
  return 0;
}

int lua_checkudata_static_helper_bad(lua_State* state) {
  return *(int*)luaL_checkudata(state, 1, "value");
}
