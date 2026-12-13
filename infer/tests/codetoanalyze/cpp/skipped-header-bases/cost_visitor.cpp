/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Every record derives from Visitor, whose methods name them all.
#define BASE Visitor
#include "lib/cost_records.h"

int use(First& record, Visitor& visitor) { return visitor.visit(record); }
