/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Control flow stops at a call to a [[noreturn]] function, so the code that only the call
// leads to is removed before the analysis. A value stored before the call and read only in
// that code is still used by the program: the same code runs with a function that
// returns, as in a logging macro shared by fatal and non-fatal loggers. This holds only
// when the call is the only one in its node that may end control and nothing runs after it
// there, and only for a read in the straight-line code after it, before a branch, a write
// of the variable, a throw, another such call or a call that may not return, such as one
// through a pointer. The read must feed a use in its node, and the variable's address must
// not be taken.

namespace noreturn_cut {

[[noreturn]] void fatal_log(const char*, ...);
void warn_log(const char*, ...);
void returning_call();
int* status_location();
extern int g_status;
int f();
int g();
void use(int);

// errno is usually an lvalue like this one, so [decltype(errno)] is a reference type.
#define MY_STATUS (*status_location())

#define LOG_KEEPING_STATUS(log, fmt, ...)            \
  do {                                               \
    decltype(MY_STATUS) saved_status = MY_STATUS;    \
    log(fmt ": %d", ##__VA_ARGS__, MY_STATUS);       \
    MY_STATUS = saved_status;                        \
  } while (0)

#define LOG_KEEPING_GLOBAL(log, msg) \
  do {                               \
    int saved = g_status;            \
    log(msg);                        \
    g_status = saved;                \
  } while (0)

void fatal_reference_save_ok(int fd) { LOG_KEEPING_STATUS(fatal_log, "fd %d", fd); }

void warn_reference_save_ok(int fd) { LOG_KEEPING_STATUS(warn_log, "fd %d", fd); }

void fatal_value_save_ok() { LOG_KEEPING_GLOBAL(fatal_log, "failed"); }

void warn_value_save_ok() { LOG_KEEPING_GLOBAL(warn_log, "failed"); }

void warn_then_fatal_ok(int fatal) {
  LOG_KEEPING_GLOBAL(warn_log, "first");
  if (fatal) {
    LOG_KEEPING_GLOBAL(fatal_log, "second");
  }
}

// The variable is also read before the call, but that read does not use the second store.
void reused_local_ok() {
  int saved = g_status;
  warn_log("first");
  g_status = saved;
  saved = g_status;
  fatal_log("second");
  g_status = saved;
}

void read_after_noreturn_ok() {
  int x = f();
  fatal_log("failed");
  use(x);
}

// The load is discarded: nothing uses the value.
void discarded_read_bad() {
  int x = f();
  fatal_log("failed");
  0 * x;
}

// Limitation: the read is in a branch, which could be the one the store's own path rules
// out (see correlated_overwrite_bad), so it does not count.
void FP_read_in_removed_branch_ok(int c) {
  int saved = g_status;
  fatal_log("failed");
  if (c) {
    g_status = saved;
  }
}

// The read after the join is reachable without the call: it reads what the other paths
// stored.
void read_after_join_bad(int bad) {
  int x = 0;
  if (bad) {
    x = f();
    fatal_log("failed");
  }
  use(x);
}

// The removed code does not read the variable before control reaches reachable code again.
void removed_code_then_reachable_read_bad(int bad) {
  int x = 0;
  if (bad) {
    x = f();
    fatal_log("failed");
    g_status = 1;
  }
  use(x);
}

// A default that every branch overwrites, except one that does not return.
int default_overwritten_or_fatal_bad(int k) {
  int mode = 3;
  if (k == 1) {
    mode = 1;
  } else if (k == 2) {
    mode = 2;
  } else {
    fatal_log("bad mode");
  }
  return mode;
}

void not_read_after_noreturn_bad() {
  int x = f();
  fatal_log("failed");
}

void overwritten_after_noreturn_bad() {
  int x = f();
  fatal_log("failed");
  x = g();
  use(x);
}

// Only the second store is read after the call.
void overwritten_before_noreturn_bad() {
  int x = f();
  x = g();
  fatal_log("failed");
  use(x);
}

void read_before_noreturn_overwritten_after_bad() {
  int x = f();
  use(x);
  x = g();
  fatal_log("failed");
}

// The removed code reads the pointer, which is not reported, but it writes `x` through it.
void write_through_pointer_bad() {
  int x;
  int* p = &x;
  x = f();
  fatal_log("failed");
  *p = g();
  use(x);
}

void write_through_reference_bad() {
  int x;
  int& r = x;
  x = f();
  fatal_log("failed");
  r = g();
  use(x);
}

// Taking the address does not read the value.
void address_only_bad() {
  int x = f();
  fatal_log("failed");
  int* p = &x;
  (void)p;
}

// Limitation: a variable whose address is taken never counts, even for a read through it.
void FP_read_through_pointer_ok() {
  int x;
  int* p = &x;
  x = f();
  fatal_log("failed");
  use(*p);
}

void read_under_if_false_bad() {
  int x = f();
  fatal_log("failed");
  if (false) {
    use(x);
  }
}

void read_under_while_false_bad() {
  int x = f();
  fatal_log("failed");
  while (false) {
    use(x);
  }
}

void read_under_switch_case_not_taken_bad() {
  int x = f();
  fatal_log("failed");
  switch (0) {
    case 0:
      break;
    case 1:
      use(x);
  }
}

// The only read is on the path that overwrote the first value, whether or not the call
// returns.
void correlated_overwrite_bad(bool b) {
  int x = f();
  if (b) {
    x = g();
  }
  fatal_log("failed");
  if (b) {
    use(x);
  }
}

// Limitation: the returned value goes through a temporary to the next node, so the load does
// not feed a use in its own node.
int FP_read_by_return_ok() {
  int x = f();
  fatal_log("failed");
  return x;
}

int read_by_return_after_returning_call_ok() {
  int x = f();
  returning_call();
  return x;
}

// Two calls that do not return in one node: the read is behind the second as well.
void two_noreturn_calls_in_node_bad() {
  int x = f();
  (fatal_log("first"), fatal_log("second"));
  use(x);
}

// One call that does not return, after a call that does: the read is behind it only.
void noreturn_call_after_returning_call_in_node_ok() {
  int x = f();
  (returning_call(), fatal_log("failed"));
  use(x);
}

// The second store runs after the call in the same node, so it never runs.
void store_after_noreturn_call_in_node_bad() {
  int x = f();
  (fatal_log("failed"), x = g());
  use(x);
}

void second_noreturn_call_bad() {
  int x = f();
  fatal_log("first");
  fatal_log("second");
  use(x);
}

// The second call that does not return is in the same expression as the read, so in the same
// node, or in its own node.
void second_noreturn_call_in_expression_bad() {
  int x = f();
  fatal_log("first");
  (fatal_log("second"), use(x));
}

void second_noreturn_call_in_argument_bad() {
  int x = f();
  fatal_log("first");
  use((fatal_log("second"), x));
}

void read_before_second_noreturn_call_ok() {
  int x = f();
  fatal_log("first");
  (use(x), fatal_log("second"));
}

// A call through a pointer, to a function object or by dynamic dispatch may not return either.
typedef void __attribute__((noreturn)) noreturn_fn();

void second_noreturn_call_through_pointer_bad(noreturn_fn* fail) {
  int x = f();
  fatal_log("first");
  fail();
  use(x);
}

void second_noreturn_call_in_lambda_bad() {
  int x = f();
  fatal_log("first");
  [] { fatal_log("second"); }();
  use(x);
}

struct Failer {
  virtual void fail();
};

struct FatalFailer : Failer {
  [[noreturn]] void fail() override;
};

void second_noreturn_call_by_dispatch_bad(Failer* failer) {
  int x = f();
  fatal_log("first");
  failer->fail();
  use(x);
}

// The arguments of such a call are evaluated before it.
void read_by_call_through_pointer_ok(void (*consume)(int)) {
  int x = f();
  fatal_log("failed");
  consume(x);
}

void loop_may_skip_read_bad(bool b) {
  int x = f();
  fatal_log("failed");
  while (b) {
  }
  use(x);
}

void read_first_in_do_loop_ok(bool b) {
  int x = f();
  fatal_log("failed");
  do {
    use(x);
    x = g();
  } while (b);
}

// Limitation: the condition of an endless loop still has an exit edge, which reads nothing.
void FP_read_in_endless_loop_ok() {
  int x = f();
  fatal_log("failed");
  for (;;) {
    use(x);
  }
}

struct Pair {
  int a;
  int b;
  Pair(int x, int y) : a(x), b(y) {}
};

// Limitation: the constructor takes the address of the object, so it never counts.
void FP_aggregate_read_ok() {
  Pair value(f(), g());
  fatal_log("failed");
  use(value.b);
}

// Limitation: only normal paths are followed, so a read in a handler does not count.
void FP_read_in_handler_ok() {
  int x = f();
  fatal_log("failed");
  try {
    throw 1;
  } catch (...) {
    use(x);
  }
}

// The throw never reaches the read, and the handler does not read the variable.
void throw_bypasses_read_bad() {
  int x = f();
  fatal_log("failed");
  try {
    throw 1;
    use(x);
  } catch (...) {
    use(0);
  }
}

// The handler overwrites the variable before the read.
void handler_overwrites_bad() {
  int x = f();
  fatal_log("failed");
  try {
    throw 1;
  } catch (...) {
    x = g();
  }
  use(x);
}

void read_in_handler_after_returning_call_ok() {
  int x = f();
  returning_call();
  try {
    throw 1;
  } catch (...) {
    use(x);
  }
}

int dead_store_bad(int a) {
  int x = a * 2;
  x = a * 3;
  return x;
}

} // namespace noreturn_cut
