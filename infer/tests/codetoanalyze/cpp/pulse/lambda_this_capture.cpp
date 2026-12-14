/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

namespace lambda_this_capture {

// a lambda that uses [this] as the enclosing object
struct Obj {
  int x = 0;

  void set_x_by_ref_capture() {
    auto f = [&]() { x = 5; };
    f();
  }

  void set_x_by_this_capture() {
    auto f = [this]() { x = 5; };
    f();
  }

  int get_x_by_copy_capture() {
    auto f = [*this]() { return x; };
    return f();
  }

  Obj* self_by_ref_capture() {
    Obj* p = nullptr;
    auto f = [&]() { p = this; };
    f();
    return p;
  }

  Obj* self_by_this_capture() {
    Obj* p = nullptr;
    auto f = [this, &p]() { p = this; };
    f();
    return p;
  }

  Obj* self_via_local() {
    Obj* p = nullptr;
    Obj* self = this;
    auto f = [&]() { p = self; };
    f();
    return p;
  }

  std::shared_ptr<Obj> owner_by_ref_capture() {
    std::shared_ptr<Obj> owner;
    auto f = [&]() { owner = std::shared_ptr<Obj>(this); };
    f();
    return owner;
  }
};

void member_write_by_ref_capture_bad() {
  Obj o;
  o.set_x_by_ref_capture();
  if (o.x == 5) {
    int* q = nullptr;
    *q = 1;
  }
}

void member_write_by_this_capture_bad() {
  Obj o;
  o.set_x_by_this_capture();
  if (o.x == 5) {
    int* q = nullptr;
    *q = 1;
  }
}

void member_write_by_this_capture_ok() {
  Obj o;
  o.set_x_by_this_capture();
  if (o.x != 5) {
    int* q = nullptr;
    *q = 1;
  }
}

void member_read_by_copy_capture_bad() {
  Obj o;
  o.x = 3;
  if (o.get_x_by_copy_capture() == 3) {
    int* q = nullptr;
    *q = 1;
  }
}

void self_by_ref_capture_bad() {
  Obj o;
  if (o.self_by_ref_capture() == &o) {
    int* q = nullptr;
    *q = 1;
  }
}

void self_by_ref_capture_ok() {
  Obj o;
  if (o.self_by_ref_capture() != &o) {
    int* q = nullptr;
    *q = 1;
  }
}

void self_by_this_capture_bad() {
  Obj o;
  if (o.self_by_this_capture() == &o) {
    int* q = nullptr;
    *q = 1;
  }
}

void self_by_this_capture_ok() {
  Obj o;
  if (o.self_by_this_capture() != &o) {
    int* q = nullptr;
    *q = 1;
  }
}

// control: the same lambda over a local copy of [this]
void self_via_local_bad() {
  Obj o;
  if (o.self_via_local() == &o) {
    int* q = nullptr;
    *q = 1;
  }
}

void owner_by_ref_capture_bad() {
  Obj* o = new Obj();
  o->x = 7;
  std::shared_ptr<Obj> s = o->owner_by_ref_capture();
  if (s->x == 7) {
    int* q = nullptr;
    *q = 1;
  }
}

void owner_by_ref_capture_ok() {
  Obj* o = new Obj();
  o->x = 7;
  std::shared_ptr<Obj> s = o->owner_by_ref_capture();
  if (s->x != 7) {
    int* q = nullptr;
    *q = 1;
  }
}

} // namespace lambda_this_capture
