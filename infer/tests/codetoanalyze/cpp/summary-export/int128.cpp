/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// 128-bit integers as template arguments (section 5.3): a record with such a field, reached
// through a procedure the file writes, and a procedure that reads the field

template <class T>
struct Box {
  int tag;
  T v;
};

int box_tag(Box<__int128>* b) { return b->tag; }

int box_utag(Box<unsigned __int128>* b) { return b->tag; }

long box_low(Box<__int128>* b) { return (long)b->v; }
