/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

struct lua_State;
// The Lua 5.1 to 5.4 API: luaL_checkudata returns the userdata at the index when its metatable is
// the one registered under the name, and otherwise raises a type error with longjmp; luaL_testudata
// returns null instead.
extern "C" void* luaL_checkudata(lua_State*, int, const char*);
extern "C" void* luaL_testudata(lua_State*, int, const char*);
extern "C" int luaL_typeerror(lua_State*, int, const char*);

void report_missing(const char* name);

namespace other {
// Not Lua's function: a returning function that may answer null.
void* luaL_checkudata(lua_State*, int, const char*);
} // namespace other

// Not Lua's function either: a C++ overload of the same name, which returns null.
void* luaL_checkudata(lua_State*, long, const char*) { return nullptr; }

namespace lua_checkudata {
struct Point {
  int x;
  int* cache;
};

int defensive_check_ok(lua_State* state) {
  Point* point = static_cast<Point*>(luaL_checkudata(state, 1, "Point"));
  if (point == nullptr) {
    report_missing("Point");
  }
  return point->x;
}

Point* check_point(lua_State* state, int index) {
  return static_cast<Point*>(luaL_checkudata(state, index, "Point"));
}

int checked_through_helper_ok(lua_State* state) {
  Point* point = check_point(state, 2);
  if (!point) {
    report_missing("Point");
  }
  return point->x;
}

// already silent before the model: the explicit type error stops the null path
int checked_then_typeerror_ok(lua_State* state) {
  void* data = luaL_checkudata(state, 1, "Point");
  if (data == nullptr) {
    luaL_typeerror(state, 1, "Point");
  }
  return static_cast<Point*>(data)->x;
}

int null_field_bad(lua_State* state) {
  Point* point = static_cast<Point*>(luaL_checkudata(state, 1, "Point"));
  point->cache = nullptr;
  return *point->cache;
}

int checked_null_field_bad(lua_State* state) {
  Point* point = static_cast<Point*>(luaL_checkudata(state, 1, "Point"));
  if (point->cache == nullptr) {
    report_missing("cache");
  }
  return *point->cache;
}

int freed_userdata_bad(lua_State* state) {
  Point* point = static_cast<Point*>(luaL_checkudata(state, 1, "Point"));
  free(point);
  return point->x;
}

int testudata_may_be_null_bad(lua_State* state) {
  Point* point = static_cast<Point*>(luaL_testudata(state, 1, "Point"));
  if (point == nullptr) {
    report_missing("Point");
  }
  return point->x;
}

int other_checkudata_bad(lua_State* state) {
  Point* point = static_cast<Point*>(other::luaL_checkudata(state, 1, "Point"));
  if (point == nullptr) {
    report_missing("Point");
  }
  return point->x;
}

int global_overload_bad(lua_State* state) {
  return static_cast<Point*>(luaL_checkudata(state, 1L, "Point"))->x;
}

int null_bad() {
  Point* point = nullptr;
  return point->x;
}
} // namespace lua_checkudata
