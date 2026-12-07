/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <mutex>

// Public methods of the class in another translation unit that reach a protected helper. Each
// helper is defined, and called with the lock held, in protected_cross_tu_votes_base.cpp;
// protected_cross_tu_votes_callers.cpp holds the other public methods.
namespace protected_cross_tu_votes {

// The other unit calls the helper on an object taken by value, a copy that no other thread can
// reach. Must stay silent.
class ByValueCopy {
 public:
  void update(int x);
  int inspect_copy(ByValueCopy copy);

 protected:
  int inspect_ok();

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The same through a reference, which may name the object that update() writes.
class SharedReference {
 public:
  void update(int x);
  int inspect_other(SharedReference& other);

 protected:
  int inspect_bad();

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// A public method in the other unit reaches the helper by two routes to the same access: through
// a public method that requires the lock, passed a guard that holds none, and through a private
// method. The private route takes the helper's credit away whichever call comes first.
class PublicRouteFirst {
 public:
  void update(int x);
  int guarded_read_ok(std::unique_lock<std::mutex>& held);
  int read_both_routes();

 protected:
  int helper_bad();

 private:
  int private_read();

  std::mutex mutex_;
  int value_ = 0;
};

class PrivateRouteFirst {
 public:
  void update(int x);
  int guarded_read_ok(std::unique_lock<std::mutex>& held);
  int read_both_routes();

 protected:
  int helper_bad();

 private:
  int private_read();

  std::mutex mutex_;
  int value_ = 0;
};

// The other unit calls the helper on a copy taken by value and passes the shared object as the
// argument. Through the shared object the helper only reads a field that nothing writes after
// construction; its read of value_ is on the private copy. Must stay silent.
class SplitOwnership {
 public:
  void update(int x);
  int inspect_copy(SplitOwnership copy);

 protected:
  int inspect_ok(SplitOwnership& peer);

 private:
  std::mutex mutex_;
  int value_ = 0;
  int seed_ = 1;
};

// A view taken by value is a copy, but the pointer in it still leads to the object it views,
// which update() writes.
class CopiedView {
 public:
  struct View {
    CopiedView* target;
  };
  void update(int x);
  int inspect_view(View copy);

 protected:
  int inspect_bad();

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// All in the helper's own file: a public method reaches the helper on another object, passed by
// reference, through a public method that requires the lock and is given a guard that holds none.
// The method's own read is left to its callers, which pass the object, so the helper reports it.
class GuardThroughReference {
 public:
  void update(int x);
  int guarded_read_ok(std::unique_lock<std::mutex>& held);
  int read_other(GuardThroughReference& other);

 protected:
  int helper_bad();

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// Known false negative: a public method in the other unit calls two helpers without the lock, and
// both read the same field. The two reads are equal accesses of the method, which keeps only the
// first call's trace, so only the first helper is reported. The check of derived classes misses the
// second helper in the same way.
class EqualReadsLeftFirst {
 public:
  void update_left(int x);
  void update_right(int x);
  int read_both();

 protected:
  int left_bad();
  int FN_right_bad();

 private:
  std::mutex mutex_;
  int value_ = 0;
};

class EqualReadsRightFirst {
 public:
  void update_left(int x);
  void update_right(int x);
  int read_both();

 protected:
  int FN_left_bad();
  int right_bad();

 private:
  std::mutex mutex_;
  int value_ = 0;
};

} // namespace protected_cross_tu_votes
