/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

typedef struct lua_State lua_State;

// Lua's prototype, but an assembler label makes calls go to
// lua_checkudata_lookup_handle, which returns null. Infer drops C assembler
// labels from procedure names, so the call is taken for Lua's function: fixing
// this needs a frontend and capture change.
void* luaL_checkudata(lua_State* _Nonnull, int, const char*) __asm__(
    "lua_checkudata_lookup_handle");

void* lua_checkudata_lookup_handle(lua_State* state,
                                   int index,
                                   const char* name) {
  return 0;
}

int FN_lua_checkudata_asm_label_bad(lua_State* state) {
  int* value = luaL_checkudata(state, 1, "value");
  if (!value)
    return *(int*)0;
  return *value;
}
