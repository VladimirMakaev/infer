/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

typedef struct lua_State lua_State;
void* luaL_checkudata(lua_State* _Nonnull, int, const char*);

// A failed type check raises a Lua error with longjmp, which a protected call
// catches: the memory the callback allocated is never freed.
int lua_checkudata_cleanup_skipped_by_error_bad(lua_State* state) {
  char* buffer = malloc(128);
  if (buffer == NULL)
    return 0;
  if (luaL_checkudata(state, 1, "value") == NULL)
    return 0;
  free(buffer);
  return 0;
}

int lua_checkudata_buffer_held_across_check_bad(lua_State* state) {
  char* buffer = malloc(128);
  void* userdata = luaL_checkudata(state, 1, "value");
  free(buffer);
  return userdata != NULL;
}

int lua_checkudata_buffer_freed_before_check_ok(lua_State* state) {
  char* buffer = malloc(128);
  free(buffer);
  return luaL_checkudata(state, 1, "value") != NULL;
}
