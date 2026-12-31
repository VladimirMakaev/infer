/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>
#include <vector>

#include "lib/skipped.h"

// A callee deletes an object and the caller then reads through a pointer to its field. The caller
// knows that the pointer dangles only if the delete releases the storage: neither the class nor a
// base declares its own operator delete or a virtual destructor. The bases' records are missing
// from this file's type environment, so the frontend decides it on their declarations.

void destroy_quiet(QuietNode* n) { delete n; }

void destroy_quiet_pool(QuietPoolNode* n) { delete n; }

void destroy_quiet_virtual(QuietVirtualNode* n) { delete n; }

int quiet_node_field_after_callee_delete_bad() {
  QuietNode* n = new QuietNode();
  int* p = &n->f;
  destroy_quiet(n);
  return *p;
}

int quiet_node_value_before_callee_delete_ok() {
  QuietNode* n = new QuietNode();
  int x = n->f;
  destroy_quiet(n);
  return x;
}

// keeps the storage, constructing a replacement in it
void QuietPoolBase::operator delete(void* p) { ::new (p) QuietPoolNode{{0}, 42}; }

int quiet_pool_node_field_after_callee_delete_ok() {
  QuietPoolNode* n = new QuietPoolNode();
  int* p = &n->f;
  destroy_quiet_pool(n);
  return *p;
}

struct PooledVirtualNode : QuietVirtualNode {
  // keeps the storage, constructing a replacement in it
  static void operator delete(void* p) { ::new (p) PooledVirtualNode(); }
};

// QuietVirtualBase's virtual destructor lets the dynamic type select the deallocation function
int quiet_virtual_node_field_after_callee_delete_ok(QuietVirtualNode* n) {
  int* p = &n->f;
  destroy_quiet_virtual(n);
  return *p;
}

int pooled_virtual_node_field_after_callee_delete_ok() {
  return quiet_virtual_node_field_after_callee_delete_ok(new PooledVirtualNode());
}

// the bases of std::vector are in a library header as well
struct VecNode : std::vector<int> {
  int f;
};

void destroy_vec_node(VecNode* n) { delete n; }

int vec_node_field_after_callee_delete_bad() {
  VecNode* n = new VecNode();
  int* p = &n->f;
  destroy_vec_node(n);
  return *p;
}

int vec_node_value_before_callee_delete_ok() {
  VecNode* n = new VecNode();
  int x = n->f;
  destroy_vec_node(n);
  return x;
}

// control: the delete in the same procedure is reported whatever the bases
int quiet_node_field_after_local_delete_bad() {
  QuietNode* n = new QuietNode();
  int* p = &n->f;
  delete n;
  return *p;
}
