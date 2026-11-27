/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct MessagePair { int first; int second; };
struct MessageOuter { MessagePair inner; int tail; };

int field_message_local_bad() {
  MessagePair p;
  p.first = 1;
  return p.second;
}

int field_message_pointer_bad() {
  MessagePair p;
  MessagePair* q = &p;
  p.first = 1;
  return q->second;
}

int field_message_nested_bad() {
  MessageOuter o;
  o.tail = 1;
  return o.inner.second;
}

int field_message_join_bad(bool flag) {
  MessagePair p;
  if (flag) p.first = 1;
  else p.first = 2;
  return p.second;
}

int field_message_scalar_bad() {
  int x;
  return x;
}

int field_message_copy_bad() {
  MessagePair input;
  MessagePair copy = input;
  return copy.first;
}

template <class T> int field_message_template_bad() {
  MessagePair pair;
  pair.first = sizeof(T);
  return pair.second;
}

int field_message_template_char_bad() {
  return field_message_template_bad<char>();
}

int field_message_initialized_ok() {
  MessagePair p{1, 2};
  return p.second;
}
