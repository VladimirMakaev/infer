/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// 2048 records Derived_ followed by 11 binary digits, all derived from BASE, and a record Visitor
// with one method per record. The includer defines BASE.

#define RECORDS1(M, p) M(p##0) M(p##1)
#define RECORDS2(M, p) RECORDS1(M, p##0) RECORDS1(M, p##1)
#define RECORDS3(M, p) RECORDS2(M, p##0) RECORDS2(M, p##1)
#define RECORDS4(M, p) RECORDS3(M, p##0) RECORDS3(M, p##1)
#define RECORDS5(M, p) RECORDS4(M, p##0) RECORDS4(M, p##1)
#define RECORDS6(M, p) RECORDS5(M, p##0) RECORDS5(M, p##1)
#define RECORDS7(M, p) RECORDS6(M, p##0) RECORDS6(M, p##1)
#define RECORDS8(M, p) RECORDS7(M, p##0) RECORDS7(M, p##1)
#define RECORDS9(M, p) RECORDS8(M, p##0) RECORDS8(M, p##1)
#define RECORDS10(M, p) RECORDS9(M, p##0) RECORDS9(M, p##1)
#define RECORDS11(M, p) RECORDS10(M, p##0) RECORDS10(M, p##1)

#define DECLARE(name) struct name;
#define VISIT(name) int visit(name& record);
#define DEFINE(name) \
  struct name : BASE { \
    int value; \
  };

struct Root {};

RECORDS11(DECLARE, Derived_)

struct Visitor {
  RECORDS11(VISIT, Derived_)
};

RECORDS11(DEFINE, Derived_)

using First = Derived_00000000000;
