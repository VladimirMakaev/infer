/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

typedef struct lua_State lua_State;
// luaL_checkudata raises a type error instead of returning null; luaL_testudata
// returns null.
void* luaL_checkudata(lua_State* _Nonnull, int, const char*);
void* luaL_testudata(lua_State* _Nonnull, int, const char*);

void lua_report_missing(const char* name);

struct lua_point {
  int x;
};

int lua_checkudata_defensive_ok(lua_State* state) {
  struct lua_point* point = luaL_checkudata(state, 1, "point");
  if (point == 0) {
    lua_report_missing("point");
  }
  return point->x;
}

int lua_testudata_may_be_null_bad(lua_State* state) {
  struct lua_point* point = luaL_testudata(state, 1, "point");
  if (point == 0) {
    lua_report_missing("point");
  }
  return point->x;
}
