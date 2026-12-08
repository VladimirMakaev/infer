/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "counter.h"

// This file never constructs or destroys a Counter, and counter.h, which is not
// this file's own header, declares its constructor and destructor: the file has
// no procedure and no attributes for them, and only the class lists them. They
// are declared with the class.
void incr_counter(Counter* c) { c->incr(); }
