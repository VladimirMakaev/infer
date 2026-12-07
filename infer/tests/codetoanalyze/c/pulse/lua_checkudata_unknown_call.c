/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// luaL_checkudata stays a call to an unknown function: argument checks and
// taint propagation still apply.
typedef struct lua_State lua_State;
void* luaL_checkudata(lua_State* _Nonnull, int, const char*);
void* luaL_testudata(lua_State* _Nonnull, int, const char*);
char* string_source(void);
void sink_string(const char*);

void lua_checkudata_null_state_bad(void) {
  lua_State* state = 0;
  (void)luaL_checkudata(state, 1, "value");
}

void lua_testudata_null_state_bad(void) {
  lua_State* state = 0;
  (void)luaL_testudata(state, 1, "value");
}

void lua_checkudata_tainted_state_bad(void) {
  lua_State* state = (lua_State*)string_source();
  sink_string(luaL_checkudata(state, 1, "value"));
}

void lua_testudata_tainted_state_bad(void) {
  lua_State* state = (lua_State*)string_source();
  sink_string(luaL_testudata(state, 1, "value"));
}
