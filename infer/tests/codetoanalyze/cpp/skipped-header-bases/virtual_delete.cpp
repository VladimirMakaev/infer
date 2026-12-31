/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

#include "lib/remote.h"

// A virtual destructor lets the dynamic type select the deallocation function of a scalar delete,
// not that of an array delete.

static void destroy_remote(RemoteNode* p) { delete p; }

int remote_field_after_callee_delete_bad() {
  RemoteNode* p = new RemoteNode;
  p->value = 7;
  int* field = &p->value;
  destroy_remote(p);
  return *field;
}

static void destroy_header(HeaderNode* p) { delete p; }

int header_field_after_callee_delete_bad() {
  HeaderNode* p = new HeaderNode;
  p->value = 7;
  int* field = &p->value;
  destroy_header(p);
  return *field;
}

static void destroy_remote_array(RemoteNode* p) { delete[] p; }

int remote_element_after_callee_array_delete_bad() {
  RemoteNode* p = new RemoteNode[1];
  p[0].value = 7;
  int* field = &p[0].value;
  destroy_remote_array(p);
  return *field;
}

// keeps the storage, constructing a replacement in it
void PooledArrayNode::operator delete[](void* p) noexcept { ::new (p) PooledArrayNode{42}; }

static void destroy_pooled_array(PooledArrayNode* p) { delete[] p; }

int pooled_element_after_callee_array_delete_ok() {
  PooledArrayNode* p = new PooledArrayNode[1];
  p[0].value = 7;
  int* field = &p[0].value;
  destroy_pooled_array(p);
  return *field;
}

struct FinalNode final {
  int value;
  virtual ~FinalNode();
};

FinalNode::~FinalNode() {}

static void destroy_final(FinalNode* p) { delete p; }

// a final class is its own dynamic type, but finality is not taken into account
int FN_final_field_after_callee_delete_bad() {
  FinalNode* p = new FinalNode;
  p->value = 7;
  int* field = &p->value;
  destroy_final(p);
  return *field;
}
