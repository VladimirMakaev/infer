/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The same records and methods as cost_visitor.cpp, but every record derives from the empty Root.
#define BASE Root
#include "lib/cost_records.h"

int use(First& record, Visitor& visitor) { return visitor.visit(record); }
