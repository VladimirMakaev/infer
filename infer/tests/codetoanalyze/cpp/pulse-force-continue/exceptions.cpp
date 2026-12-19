/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>
#include <string_view>

namespace force_continue_exceptions {

// copy constructors that are not noexcept: Pulse models their throw as an exception
struct AlwaysThrows {
  int value;
  explicit AlwaysThrows(int n) : value(n) {}
  AlwaysThrows(const AlwaysThrows&) { throw 1; }
};

struct MayThrow {
  int value;
  explicit MayThrow(int n) : value(n) {}
  MayThrow(const MayThrow& other) : value(other.value) {
    if (other.value < 0) {
      throw 1;
    }
  }
};

struct Holder {
  AlwaysThrows member;
  explicit Holder(int n) : member(n) {}
  Holder(const Holder& other) : member(other.member) {}
};

struct ImplicitHolder {
  AlwaysThrows member;
  explicit ImplicitHolder(int n) : member(n) {}
};

int observed = 0;

void store_one(int* q) { *q = 1; }

void copy_always_throws(const AlwaysThrows& a) { AlwaysThrows copy(a); }

void call_copy_always_throws(const AlwaysThrows& a) { copy_always_throws(a); }

void copy_may_throw(const MayThrow& m) { MayThrow copy(m); }

void substr_past_end() { (void)std::string_view("ab").substr(5); }

// Limitation: every path of the helper raises, which leaves it without a summary, and
// force-continue then treats the call as unknown
int FP_deref_after_helper_throws_ok(const AlwaysThrows& a) {
  copy_always_throws(a);
  int* p = nullptr;
  return *p;
}

int FP_deref_after_helper_of_helper_throws_ok(const AlwaysThrows& a) {
  call_copy_always_throws(a);
  int* p = nullptr;
  return *p;
}

int FP_deref_after_member_copy_throws_ok(const Holder& h) {
  Holder copy(h);
  int* p = nullptr;
  return *p;
}

int FP_deref_after_implicit_member_copy_throws_ok(const ImplicitHolder& h) {
  ImplicitHolder copy(h);
  int* p = nullptr;
  return *p;
}

int FP_deref_after_substr_helper_throws_ok() {
  substr_past_end();
  int* p = nullptr;
  return *p;
}

int deref_after_helper_may_throw_bad() {
  MayThrow m(1);
  copy_may_throw(m);
  int* p = nullptr;
  return *p;
}

// a handler resumes after the exception: the code after it runs, and so do the callers of a
// procedure that handles it

void copy_caught_inside(const AlwaysThrows& a) {
  try {
    AlwaysThrows copy(a);
    observed++;
  } catch (int) {
    observed = 1;
  }
}

void helper_caught_inside(const AlwaysThrows& a) {
  try {
    copy_always_throws(a);
  } catch (...) {
  }
}

void helper_caught_inside_then_store(const AlwaysThrows& a, int* q) {
  try {
    copy_always_throws(a);
    store_one(q);
  } catch (...) {
  }
}

void call_helper_caught_inside(const AlwaysThrows& a) { helper_caught_inside(a); }

void recover_or_throw(const AlwaysThrows& a, bool recover) {
  if (recover) {
    copy_caught_inside(a);
    return;
  }
  copy_always_throws(a);
}

int deref_after_copy_caught_inside_bad(const AlwaysThrows& a) {
  copy_caught_inside(a);
  int* p = nullptr;
  return *p;
}

int deref_after_helper_caught_inside_bad(const AlwaysThrows& a) {
  helper_caught_inside(a);
  int* p = nullptr;
  return *p;
}

int deref_after_helper_caught_inside_then_store_bad(const AlwaysThrows& a,
                                                    int* q) {
  helper_caught_inside_then_store(a, q);
  int* p = nullptr;
  return *p;
}

int deref_after_call_helper_caught_inside_bad(const AlwaysThrows& a) {
  call_helper_caught_inside(a);
  int* p = nullptr;
  return *p;
}

int deref_after_recovering_path_bad(const AlwaysThrows& a) {
  recover_or_throw(a, true);
  int* p = nullptr;
  return *p;
}

int deref_after_helper_caught_bad(const AlwaysThrows& a) {
  try {
    copy_always_throws(a);
  } catch (...) {
  }
  int* p = nullptr;
  return *p;
}

int deref_after_helper_caught_then_store_bad(const AlwaysThrows& a, int* q) {
  try {
    copy_always_throws(a);
    store_one(q);
  } catch (...) {
  }
  int* p = nullptr;
  return *p;
}

int deref_after_helper_caught_by_type_bad(const AlwaysThrows& a) {
  try {
    copy_always_throws(a);
    observed++;
  } catch (int) {
    observed = 2;
  }
  int* p = nullptr;
  return *p;
}

int deref_after_helper_of_helper_caught_bad(const AlwaysThrows& a) {
  try {
    call_copy_always_throws(a);
  } catch (...) {
  }
  int* p = nullptr;
  return *p;
}

int deref_after_substr_helper_caught_bad() {
  try {
    substr_past_end();
  } catch (...) {
  }
  int* p = nullptr;
  return *p;
}

int leak_after_helper_caught_bad(const AlwaysThrows& a) {
  int* x = (int*)malloc(sizeof(int));
  try {
    copy_always_throws(a);
  } catch (...) {
  }
  return x == nullptr ? 0 : 1;
}

// what a procedure did before calling a helper that raises is reported at its end

void leak_before_helper_throws_bad(const AlwaysThrows& a) {
  int* x = (int*)malloc(sizeof(int));
  observed = x == nullptr ? 0 : 1;
  copy_always_throws(a);
}

void unnecessary_copy_before_helper_throws_bad(const std::string& text,
                                               const AlwaysThrows& a) {
  std::string local = text;
  observed = local.size();
  copy_always_throws(a);
}

void const_refable_before_helper_throws_bad(std::string text,
                                            const AlwaysThrows& a) {
  observed = text.size();
  copy_always_throws(a);
}

// what the helper did before raising stays visible to a caller that catches the exception

void null_out_then_throw(int** out, const AlwaysThrows& a) {
  *out = nullptr;
  copy_always_throws(a);
}

void untouched_out_then_throw(int** out, const AlwaysThrows& a) {
  copy_always_throws(a);
}

void null_out_maybe_throw(int** out, bool b, const AlwaysThrows& a) {
  *out = nullptr;
  if (b) {
    copy_always_throws(a);
  }
}

void call_null_out_then_throw(int** out, const AlwaysThrows& a) {
  null_out_then_throw(out, a);
}

int deref_after_null_out_caught_bad(const AlwaysThrows& a) {
  int x = 0;
  int* p = &x;
  try {
    null_out_then_throw(&p, a);
  } catch (...) {
  }
  return *p;
}

int deref_after_untouched_out_caught_bad(const AlwaysThrows& a) {
  int* p = nullptr;
  try {
    untouched_out_then_throw(&p, a);
  } catch (...) {
  }
  return *p;
}

int deref_after_null_out_maybe_caught_bad(const AlwaysThrows& a) {
  int x = 0;
  int* p = &x;
  try {
    null_out_maybe_throw(&p, true, a);
  } catch (...) {
  }
  return *p;
}

int deref_after_call_null_out_caught_bad(const AlwaysThrows& a) {
  int x = 0;
  int* p = &x;
  try {
    call_null_out_then_throw(&p, a);
  } catch (...) {
  }
  return *p;
}

// Limitation: the helper raises on every path, and force-continue carries on after the call
int FP_deref_after_null_out_throws_ok(const AlwaysThrows& a) {
  int x = 0;
  int* p = &x;
  null_out_then_throw(&p, a);
  return *p;
}

// a destructor runs while the exception unwinds the caller

struct NullCleanup {
  int* ptr;
  ~NullCleanup() { *ptr = 42; }
};

void destructor_on_unwinding_bad(const AlwaysThrows& a) {
  NullCleanup local{nullptr};
  copy_always_throws(a);
}

void destructor_at_scope_end_bad() { NullCleanup local{nullptr}; }

// the call that raises is a taint sink (see .inferconfig)

int private_value() { return 7; }

void publish_then_throw(int value, const AlwaysThrows& a) {
  observed = value;
  copy_always_throws(a);
}

void taint_to_sink_that_throws_bad(const AlwaysThrows& a) {
  publish_then_throw(private_value(), a);
}

} // namespace force_continue_exceptions
