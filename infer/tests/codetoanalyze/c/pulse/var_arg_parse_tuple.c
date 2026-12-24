/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// the public CPython argument-parsing API, declared here without its header
typedef struct _object PyObject;
int PyArg_ParseTuple(PyObject* args, const char* format, ...);

// When a required "O" conversion succeeds it stores a non-null object pointer
// in its output (None is an object too), but an address passed in the variadic
// part of an unknown call is not treated as written by the call, so the null
// value stored before the call is still there after it succeeds.
int FP_parse_tuple_required_object_then_read_ok(PyObject* args) {
  PyObject* obj = NULL;
  if (!PyArg_ParseTuple(args, "O", &obj)) {
    return -1;
  }
  return *(const unsigned char*)obj;
}

// the call succeeds but writes another output, so obj is still null
int parse_tuple_other_output_then_read_bad(PyObject* args) {
  PyObject* other = NULL;
  PyObject* obj = NULL;
  if (!PyArg_ParseTuple(args, "O", &other)) {
    return -1;
  }
  return *(const unsigned char*)obj;
}
