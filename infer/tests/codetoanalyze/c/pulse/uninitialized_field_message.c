/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct MessagePair { int first; int second; };
struct MessageOuter { struct MessagePair inner; int tail; };

int field_message_local_bad(void) {
  struct MessagePair p;
  p.first = 1;
  return p.second;
}

int field_message_pointer_bad(void) {
  struct MessagePair p;
  struct MessagePair* q = &p;
  p.first = 1;
  return q->second;
}

int field_message_nested_bad(void) {
  struct MessageOuter o;
  o.tail = 1;
  return o.inner.second;
}

int field_message_join_bad(int flag) {
  struct MessagePair p;
  if (flag) p.first = 1;
  else p.first = 2;
  return p.second;
}

int field_message_scalar_bad(void) {
  int x;
  return x;
}

int field_message_copy_bad(void) {
  struct MessagePair input;
  struct MessagePair copy = input;
  return copy.first;
}

int field_message_initialized_ok(void) {
  struct MessagePair p = {1, 2};
  return p.second;
}
