/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A constructor keeps the members of the object it builds beyond the recency
// limit until a join, which has the limit: the most recent writes stay.

#define F8(p) p##0, p##1, p##2, p##3, p##4, p##5, p##6, p##7
#define F72 F8(a), F8(b), F8(c), F8(d), F8(e), F8(f), F8(g), F8(h), F8(i)
#define Z8(p) \
  p##0 = 0;   \
  p##1 = 0;   \
  p##2 = 0;   \
  p##3 = 0;   \
  p##4 = 0;   \
  p##5 = 0;   \
  p##6 = 0;   \
  p##7 = 0
#define Z72 \
  Z8(a);    \
  Z8(b);    \
  Z8(c);    \
  Z8(d);    \
  Z8(e);    \
  Z8(f);    \
  Z8(g);    \
  Z8(h);    \
  Z8(i)

struct Joined {
  int F72;
  int end;
  int* pointer;
  Joined(bool branch) {
    Z72;
    if (branch) {
      end = 1;
    } else {
      end = 2;
    }
    pointer = nullptr;
  }
};

int joined_then_dereference_null_bad(bool branch) {
  Joined object(branch);
  return *object.pointer;
}

int joined_then_read_end_ok(bool branch) {
  Joined object(branch);
  return object.end;
}
