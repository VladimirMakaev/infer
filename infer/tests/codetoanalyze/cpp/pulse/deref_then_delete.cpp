/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// no std::make_unique here: this file is also compiled with -std=c++11 by the pulse-11 case

#include <cstdint>
#include <cstdlib>
#include <memory>
#include <unistd.h>

namespace deref_then_delete {

struct Thing {
  int v;
};

// Each callee dereferences its pointer before releasing it, so a caller handing it null crashes on
// the dereference, however many calls up the null comes from.

int read_then_delete(Thing* p) {
  int x = p->v;
  delete p;
  return x;
}

int read_then_free(int* p) {
  int x = *p;
  free(p);
  return x;
}

int read_then_reset(std::unique_ptr<Thing>& p) {
  int x = p->v;
  p.reset();
  return x;
}

int forward_delete(Thing* q) { return read_then_delete(q); }

int forward_free(int* q) { return read_then_free(q); }

int forward_reset(std::unique_ptr<Thing>& q) { return read_then_reset(q); }

int delete_null_bad() { return read_then_delete(nullptr); }

int delete_null_two_levels_bad() { return forward_delete(nullptr); }

int free_null_bad() { return read_then_free(nullptr); }

int free_null_two_levels_bad() { return forward_free(nullptr); }

int reset_null_bad() {
  std::unique_ptr<Thing> t;
  return read_then_reset(t);
}

int reset_null_two_levels_bad() {
  std::unique_ptr<Thing> t;
  return forward_reset(t);
}

int delete_valid_two_levels_ok() { return forward_delete(new Thing()); }

int reset_valid_two_levels_ok() {
  std::unique_ptr<Thing> t(new Thing());
  return forward_reset(t);
}

// The callee rules null out by dereferencing, not by a test this procedure depends on, so an error
// after the call is unconditional.
int null_deref_after_delete_call_bad(Thing* q) {
  read_then_delete(q);
  int* x = nullptr;
  return *x;
}

// A pointer that was released is not null afterwards: the release only happens when it is not.
bool was_null_after_free(int* p) {
  *p = 1;
  const auto address = reinterpret_cast<std::uintptr_t>(p);
  std::free(p);
  return address == 0;
}

int impossible_null_branch_ok(int* p) {
  if (!was_null_after_free(p)) {
    return 0;
  }
  int* q = nullptr;
  return *q;
}

// Only the path that reads requires the pointer to be valid.
void maybe_read_then_delete(Thing* p, bool read) {
  if (read) {
    p->v = 0;
  }
  delete p;
}

void skipped_read_null_ok() { maybe_read_then_delete(nullptr, false); }

void read_null_bad() { maybe_read_then_delete(nullptr, true); }

// A closed descriptor only has to be valid as a descriptor, and zero is one: the null pointer it
// may equal is still freed as a no-op.
void fd_zero_close_then_free_null_ok(int fd) {
  close(fd);
  if (fd == 0) {
    free(nullptr);
  }
}

int fd_zero_close_then_free_then_null_read_bad(int fd) {
  close(fd);
  if (fd != 0) {
    return 0;
  }
  free(nullptr);
  int* p = nullptr;
  return *p;
}

// Nothing is dereferenced before the delete here, and deleting null is fine.
void just_delete(Thing* p) { delete p; }

void forward_just_delete(Thing* q) { just_delete(q); }

void delete_null_without_read_ok() { forward_just_delete(nullptr); }

// The object is gone after the delete, whatever was read before it.
int read_after_delete_bad(Thing* p) {
  int x = p->v;
  delete p;
  return x + p->v;
}

void delete_twice_bad(Thing* p) {
  p->v = 1;
  delete p;
  delete p;
}

} // namespace deref_then_delete
