/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The call operator of a lambda that captures `this` has two variables named `this`: its own
// parameter (the closure) and the captured pointer to the enclosing object. Its summary must
// still apply in the member that calls it, so that the member keeps its paths, and so do the
// callers of the member.

namespace lambda_captured_this {

struct Counter {
  int count_;

  int read_ref_capture() {
    return [&]() { return count_; }();
  }

  int read_this_capture() {
    return [this]() { return count_; }();
  }

  int read_copy_capture() {
    return [=]() { return count_; }();
  }

  int read_named_lambda() {
    auto read = [this]() { return count_; };
    return read();
  }

  int null_after_ref_capture_bad() {
    int n = [&]() { return count_; }();
    int* p = nullptr;
    return *p + n;
  }

  int null_after_this_capture_bad() {
    int n = [this]() { return count_; }();
    int* p = nullptr;
    return *p + n;
  }

  int null_after_copy_capture_bad() {
    int n = [=]() { return count_; }();
    int* p = nullptr;
    return *p + n;
  }

  int null_after_named_lambda_bad() {
    auto read = [this]() { return count_; };
    int n = read();
    int* p = nullptr;
    return *p + n;
  }

#if __cplusplus >= 201703L
  int read_star_this_capture() {
    return [*this]() { return count_; }();
  }

  // [*this] captures a copy of the object, but the frontend captures the pointer to it, so the
  // summary of this lambda is still not applied in its caller and the path stops at the call
  int FN_null_after_star_this_capture_bad() {
    int n = [*this]() { return count_; }();
    int* p = nullptr;
    return *p + n;
  }

  // the lambda writes to its own copy: the object itself still holds 1. This
  // member has no pre/post (see above), so the check after the call is never
  // reached: the case only pins that the copy is not taken for the object
  int star_this_writes_the_copy_ok() {
    count_ = 1;
    [*this]() mutable { count_ = 2; }();
    if (count_ != 1) {
      int* p = nullptr;
      return *p;
    }
    return count_;
  }
#endif

#if __cplusplus >= 201402L
  auto make_reader() {
    return [this]() { return count_; };
  }
#endif

  // [this] and [&] write to the object itself
  int this_capture_writes_the_object_ok() {
    count_ = 1;
    [this]() { count_ = 2; }();
    if (count_ != 2) {
      int* p = nullptr;
      return *p;
    }
    return count_;
  }

  int null_after_unused_this_capture_bad() {
    int n = [this]() { return 1; }();
    int* p = nullptr;
    return *p + n;
  }

  int null_after_this_and_local_capture_bad() {
    int k = 1;
    int n = [this, k]() { return count_ + k; }();
    int* p = nullptr;
    return *p + n;
  }

  // the lambda's result is known to the member: the null branch cannot run
  int lambda_result_known_ok() {
    count_ = 3;
    int n = [this]() { return count_; }();
    if (n != 3) {
      int* p = nullptr;
      return *p;
    }
    return n;
  }

  // controls
  int null_after_local_capture_bad() {
    int c = count_;
    int n = [&]() { return c; }();
    int* p = nullptr;
    return *p + n;
  }

  int null_inside_lambda_bad() {
    return [this]() {
      int* p = nullptr;
      return *p + count_;
    }();
  }
};

int caller_after_ref_capture_bad(Counter& c) {
  c.read_ref_capture();
  int* p = nullptr;
  return *p;
}

int caller_after_this_capture_bad(Counter& c) {
  c.read_this_capture();
  int* p = nullptr;
  return *p;
}

int caller_after_copy_capture_bad(Counter& c) {
  c.read_copy_capture();
  int* p = nullptr;
  return *p;
}

int caller_after_named_lambda_bad(Counter& c) {
  c.read_named_lambda();
  int* p = nullptr;
  return *p;
}

#if __cplusplus >= 201402L
// the lambda outlives the member that made it: it holds the object's address, not the member's
int stored_lambda_reads_the_object_ok(Counter& c) {
  auto read = c.make_reader();
  c.count_ = 5;
  if (read() != 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the call of the stored lambda continues into its caller
int stored_lambda_then_null_bad(Counter& c) {
  auto read = c.make_reader();
  int n = read();
  int* p = nullptr;
  return *p + n;
}
#endif

#if __cplusplus >= 201703L
// see FN_null_after_star_this_capture_bad: read_star_this_capture has no summary
int FN_caller_after_star_this_capture_bad(Counter& c) {
  c.read_star_this_capture();
  int* p = nullptr;
  return *p;
}
#endif

} // namespace lambda_captured_this
