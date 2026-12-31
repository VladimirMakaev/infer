/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// A library header the capture skips (--skip-translation-headers lib/): its records reach the type
// environment only on demand, when a translated type names them.
struct Header {
  int* node;
  int count;
};

struct Impl : Header {
  int key;
};

struct Holder {
  Impl impl;
};

struct Leaf;

// A base whose own method names a record derived from it, as a visitor's methods do.
struct Visitor {
  int* node;
  int count;
  int visit(Leaf& leaf);
};

struct Leaf : Visitor {
  int key;
};

struct LeafHolder {
  Leaf leaf;
};

// Nothing translated names the types of the bases below: no constructor call, no member access
// through a base.
struct QuietBase {
  int b;
};

struct QuietNode : QuietBase {
  int f;
};

struct QuietPoolBase {
  int b;
  static void operator delete(void* p);
};

struct QuietPoolNode : QuietPoolBase {
  int f;
};

struct QuietVirtualBase {
  int b;
  virtual ~QuietVirtualBase();
};

struct QuietVirtualNode : QuietVirtualBase {
  int f;
};

template <class>
struct PlainTag {};

template <class>
struct PoolTag {};

// Template template arguments are not part of a record's name in the type environment, so every
// specialization of Item gets the same name and shares the record translated first.
template <template <class> class Tag>
struct Item : QuietBase {
  int value;
};

template <>
struct Item<PoolTag> : QuietBase {
  int value;
  static void operator delete(void* p);
};

// empty bases that translated code does not name
struct TagA {};

struct TagB {};

struct TwoTags : TagA, TagB {
  int* p;
};

struct CtorTag {
  CtorTag();
};

struct CtorTwoTags : CtorTag, TagB {
  int* p;
};
