/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>
#include <string>
#include <utility>

// A path that stops (an error in a callee, a null test after a dereference) is carried, without
// being executed, to every later node, including both sides of every later branch. A node that
// holds only stopped paths reaches no later join, whatever those paths stopped on, so it must not
// make the join after it forget the copies tracked on the live paths. When the disjunct limit is
// what left only stopped paths there, live paths go through the code after it unanalysed, and a
// report must not rest on that code: in such a procedure a move is suggested only if the code after
// the copy never names the source, and parameters are not reported. See the "limit" cases.

namespace stopped_branch {

struct Res {
  int v;
};

struct Sink {
  int s;
};

void use_res(Res* r); // unknown
void use_str(const std::string& s); // unknown
int unknown_flag(); // unknown

// helpers that stop on one path

void deref_when_null_bad(Res* r) {
  if (r == nullptr) {
    Res* none = nullptr;
    none->v = 1;
  }
}

void abort_when_null(Res* r) {
  if (r == nullptr) {
    std::abort();
  }
}

void abort_or_deref_when_null_bad(Res* r, int mode) {
  if (r == nullptr) {
    if (mode != 0) {
      std::abort();
    }
    Res* none = nullptr;
    none->v = 1;
  }
}

void deref_when_three_bad(int k) {
  if (k == 3) {
    Res* none = nullptr;
    none->v = 1;
  }
}

void touch(Res* r) { r->v = 2; }

struct NullCheckingGuard {
  Res* r;
  ~NullCheckingGuard() {
    if (r == nullptr) {
      Res* none = nullptr;
      none->v = 1;
    }
  }
};

// the callee stops when [r] is null; the test after it is taken only by that stopped path

struct FailingCalleeThenTest {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

struct AbortOrDerefThenTest {
  void set_bad(std::string tok, Res* r, int mode) {
    tok_ = tok;
    abort_or_deref_when_null_bad(r, mode);
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

struct FailingDestructorThenTest {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    { NullCheckingGuard g{r}; }
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

// two shared pointers copied into members, then a destructor that stops on a null pointer, then a
// test of that pointer
struct SharedFieldsThenFailingDestructor {
  void set_bad(std::shared_ptr<Sink> a, std::shared_ptr<Sink> b, Res* r) {
    a_ = a;
    b_ = b;
    { NullCheckingGuard g{r}; }
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::shared_ptr<Sink> a_;
  std::shared_ptr<Sink> b_;
};

// The copy into the member is made after the branch, and copies into members are still recorded
// there.
struct CopyIntoMemberAfterDeadBranch {
  void set_bad(std::string tok, Res* r) {
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    tok_ = tok;
  }
  std::string tok_;
};

// The copy into a local variable is made after the branch. Copies into local variables are not
// recorded after a point that held only stopped paths: recording one adds facts to the states
// callers get, which this procedure's own reports must not change.
int FN_local_copy_after_dead_branch_bad(const std::string& src, Res* r) {
  deref_when_null_bad(r);
  if (r != nullptr) {
    use_res(r);
  }
  std::string held = src;
  return held.size();
}

// the null comes from this procedure
struct NullFromCallerThenTest {
  void set_bad(std::string tok, Res* r, int mode) {
    tok_ = tok;
    Res* p = mode != 0 ? r : nullptr;
    touch(p);
    if (mode != 0) {
      use_res(r);
    }
  }
  std::string tok_;
};

// the callee stops on an integer value; the true side is taken only by that stopped path
struct FailingOnValueThenTest {
  void set_bad(std::string tok, Res* r, int mode) {
    tok_ = tok;
    deref_when_three_bad(mode);
    if (mode == 3) {
      use_res(r);
    }
  }
  std::string tok_;
};

// the null depends on an unknown value
struct NullFromUnknownThenTest {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    Res* p = nullptr;
    if (unknown_flag() != 0) {
      p = r;
    }
    touch(p);
    if (p == nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

// a null test after a dereference: only a latent invalid access takes the null side
struct TestAfterDereference {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    r->v = 0;
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

struct TestAfterDereferenceAndCall {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    r->v = 0;
    touch(r);
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

// controls: reported before and after

// a side where every path crashed (a fatal exit) already keeps the other side's state
struct AbortingCalleeThenTest {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    abort_when_null(r);
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

// a stopped path without a later test
struct FailingCalleeNoTest {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    deref_when_null_bad(r);
    use_res(r);
  }
  std::string tok_;
};

// the test comes before the dereference
struct TestBeforeDereference {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    if (r != nullptr) {
      use_res(r);
    }
    r->v = 0;
  }
  std::string tok_;
};

// controls: silent before and after

// the source is used after the branch on the live side
struct SourceUsedAfterDeadBranch {
  void set_ok(std::string tok, Res* r) {
    tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    use_str(tok);
  }
  std::string tok_;
};

// every path stops after the copy: no copy is reported, only the null dereference
void null_dereference_after_copy_bad(std::string tok, Res* r) {
  std::string held = tok;
  r = nullptr;
  touch(r);
  use_str(held);
}

// the limit cases

// thirteen stopped paths when [x == 1], a normal return otherwise
void fail_many_when_one_bad(int x, int k) {
  if (x == 1) {
    Res* none = nullptr;
    if (k == 0) {
      none->v = 0;
    }
    if (k == 1) {
      none->v = 1;
    }
    if (k == 2) {
      none->v = 2;
    }
    if (k == 3) {
      none->v = 3;
    }
    if (k == 4) {
      none->v = 4;
    }
    if (k == 5) {
      none->v = 5;
    }
    if (k == 6) {
      none->v = 6;
    }
    if (k == 7) {
      none->v = 7;
    }
    if (k == 8) {
      none->v = 8;
    }
    if (k == 9) {
      none->v = 9;
    }
    if (k == 10) {
      none->v = 10;
    }
    if (k == 11) {
      none->v = 11;
    }
    none->v = 12;
  }
}

// the same with thirteen orderly exits, which are not errors
void exit_many_when_one(int x, int k) {
  if (x == 1) {
    if (k == 0) {
      std::exit(1);
    }
    if (k == 1) {
      std::exit(1);
    }
    if (k == 2) {
      std::exit(1);
    }
    if (k == 3) {
      std::exit(1);
    }
    if (k == 4) {
      std::exit(1);
    }
    if (k == 5) {
      std::exit(1);
    }
    if (k == 6) {
      std::exit(1);
    }
    if (k == 7) {
      std::exit(1);
    }
    if (k == 8) {
      std::exit(1);
    }
    if (k == 9) {
      std::exit(1);
    }
    if (k == 10) {
      std::exit(1);
    }
    if (k == 11) {
      std::exit(1);
    }
    std::exit(1);
  }
}

// In each case below, the two [x == 1] paths fill the disjunct limit at the call with stopped
// results before the two live [x == 2] paths run, so those are dropped, and the nodes after the
// call hold only stopped paths although live ones go through them.

// The skipped live paths only read the copy, so it is unnecessary on every path.
int copy_read_after_stopped_only_limit_bad(const std::string& src, int a, int b, int k, bool c) {
  std::string held = src;
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
    return held.size();
  }
  return held.size();
}

// The same with exits instead of errors: reported before the change too.
int copy_read_after_exit_only_limit_bad(const std::string& src, int a, int b, int k, bool c) {
  std::string held = src;
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    exit_many_when_one(x, k);
    return held.size();
  }
  return held.size();
}

// The skipped live paths read the source after the copy into the member, so the copy is needed on
// them. The node after the call must not vouch for what they would have done.
struct StoppedOnlyBecauseOfTheLimit {
  void set_ok(std::string tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 2;
      if (a == 0) {
        x = 1;
      }
      if (b == 0) {
        k = k + 1;
      }
      fail_many_when_one_bad(x, k);
      use_str(tok);
    }
  }
  std::string tok_;
};

// Nothing after the call reads the source, so the copy into the member is unnecessary on every
// path, the skipped ones included.
struct SourceNotReadAfterTheLimit {
  void set_bad(std::string tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 2;
      if (a == 0) {
        x = 1;
      }
      if (b == 0) {
        k = k + 1;
      }
      fail_many_when_one_bad(x, k);
    }
  }
  std::string tok_;
};

// The only read of the source after the call is refuted on every path that gets there, since [c]
// holds. With exits, the node after the call already kept the other branch's state, and the copy
// into the member is reported.
struct RefutedReadAfterExitOnlyLimit {
  void set_bad(std::string tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 2;
      if (a == 0) {
        x = 1;
      }
      if (b == 0) {
        k = k + 1;
      }
      exit_many_when_one(x, k);
      if (!c) {
        use_str(tok);
      }
    }
  }
  std::string tok_;
};

// The same with errors. The check of the code after the copy follows the control flow, not path
// conditions, so it takes the refuted read for a real one.
struct FN_RefutedReadAfterStoppedOnlyLimit {
  void set_bad(std::string tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 2;
      if (a == 0) {
        x = 1;
      }
      if (b == 0) {
        k = k + 1;
      }
      fail_many_when_one_bad(x, k);
      if (!c) {
        use_str(tok);
      }
    }
  }
  std::string tok_;
};

// copyable, and a move empties it, so whether the source was moved from changes what reading it
// gives
struct Token {
  int* p;
  std::string label;
  Token(const Token& other);
  Token& operator=(const Token& other);
  Token(Token&& other) noexcept : p(other.p), label(std::move(other.label)) {
    other.p = nullptr;
  }
  Token& operator=(Token&& other) noexcept {
    p = other.p;
    other.p = nullptr;
    label = std::move(other.label);
    return *this;
  }
  ~Token();
};

// The skipped live paths test the source after the copy into the member: had the copy been a move,
// they would return 1 instead of 2.
struct SourceTestedAfterTheLimit {
  int set_ok(Token tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 2;
      if (a == 0) {
        x = 1;
      }
      if (b == 0) {
        k = k + 1;
      }
      fail_many_when_one_bad(x, k);
      if (tok.p == nullptr) {
        return 1;
      }
      return 2;
    }
    return 0;
  }
  Token tok_;
};

void take_str(std::string s); // unknown

// The temporary passed by value is a copy of a source that no path reads again, the skipped ones
// included.
void intermediate_before_stopped_only_limit_bad(std::string tok, int a, int b, int k, bool c) {
  take_str(tok);
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
  }
}

// The same with exits: reported before this change too.
void intermediate_before_exit_only_limit_bad(std::string tok, int a, int b, int k, bool c) {
  take_str(tok);
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    exit_many_when_one(x, k);
  }
}

// The skipped live paths read the source after the temporary was made from it.
void intermediate_read_after_stopped_only_limit_ok(std::string tok, int a, int b, int k, bool c) {
  take_str(tok);
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
    use_str(tok);
  }
}

std::shared_ptr<int> kept_alive;

// The skipped live paths keep the shared pointer parameter alive beyond the call, so it is not
// only read.
int shared_parameter_kept_after_the_limit_ok(std::shared_ptr<int> sp,
                                             int a,
                                             int b,
                                             int k,
                                             bool c) {
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
    kept_alive = sp;
  }
  return *sp;
}

// The skipped live paths modify the by-value parameter, so passing it by const reference would
// not compile on them.
int parameter_written_after_the_limit_ok(std::string s, int a, int b, int k, bool c) {
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
    s.append("!");
  }
  return s.size();
}

// The arm that modifies the parameter stops right after: passing it by const reference would not
// compile there.
int parameter_written_before_stop_ok(std::string s, Res* r, bool c) {
  if (c) {
    s.append("!");
    deref_when_null_bad(r);
    if (r == nullptr) {
      use_res(r);
    }
    return 0;
  }
  return s.size();
}

// The skipped live paths return the count, which the copy made by passing by value is part of.
long shared_parameter_counted_after_the_limit_ok(std::shared_ptr<int> sp,
                                                 int a,
                                                 int b,
                                                 int k,
                                                 bool c) {
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
    return sp.use_count();
  }
  return *sp;
}

// more stopped paths than the disjunct limit, and no normal return
void fail_past_the_limit(int k) {
  if (k < 100) {
    fail_many_when_one_bad(1, k);
  } else {
    fail_many_when_one_bad(1, k - 100);
  }
}

// The stopped side fills the join, and the live side, which reads the source, can be dropped there.
struct SourceReadOnSideOfSaturatedJoin {
  void set_ok(std::string tok, int k, bool c) {
    tok_ = tok;
    if (c) {
      fail_past_the_limit(k);
    } else {
      use_str(tok);
    }
  }
  std::string tok_;
};

void may_throw(); // unknown

// The source is read in the handler, which only exceptional edges reach.
struct SourceReadInHandler {
  void set_ok(std::string tok, Res* r) {
    tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    try {
      may_throw();
    } catch (...) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// copied and moved by the compiler; a move empties [label]
struct Labelled {
  int* p;
  std::string label;
};

int published;

// The source is read in the handler by a load alone, which names it in no call: only the walk over
// exceptional edges finds it.
struct SourceLoadedInHandler {
  void set_ok(Labelled tok, Res* r) {
    tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    try {
      may_throw();
    } catch (...) {
      published = tok.p != nullptr;
    }
  }
  Labelled tok_;
};

// The source is read through a pointer taken before the copy: had the copy been a move, the label
// would be empty.
struct SourceReadThroughAlias {
  bool set_ok(Labelled tok, Res* r) {
    Labelled* alias = &tok;
    tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    return alias->label.empty();
  }
  Labelled tok_;
};

// The source is read on a path that then stops, and the procedure keeps no state of that path.
struct SourceReadBeforeStop {
  void set_ok(Labelled tok, Res* r, bool c) {
    tok_ = tok;
    if (c) {
      published = tok.p == nullptr ? 1 : 0;
      deref_when_null_bad(r);
      if (r == nullptr) {
        use_res(r);
      }
    }
  }
  Labelled tok_;
};

// The source is read later in the statement that copies it.
struct SourceReadLaterInCopyStatement {
  void set_ok(Labelled tok, Res* r) {
    tok_ = tok, use_str(tok.label);
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
  }
  Labelled tok_;
};

// The source is read earlier in the statement that copies it, which does not stop a move.
struct SourceReadEarlierInCopyStatement {
  void set_bad(Labelled tok, Res* r) {
    p_ = tok.p, tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
  }
  int* p_;
  Labelled tok_;
};

// [k == 0] dereferences null; otherwise the loop runs past what the analysis unrolls, so no path
// returns and the only spec is that latent error
void deref_null_if_zero_then_spin(int k) {
  if (k == 0) {
    int* p = nullptr;
    *p = 1;
  }
  for (int i = 0; i < 1000; i++) {
  }
}

// Without force-continue, nothing after a call whose specs have all stopped is analysed (the
// pulse-force-continue suite reports the same caller).
void FN_deref_null_after_stopped_only_callee_bad(int k) {
  deref_null_if_zero_then_spin(k);
  int* q = nullptr;
  *q = 42;
}

// loops after a point that held only stopped paths

// The two [x == 1] paths fill the disjunct limit at the call with stopped results, so no analysed
// path runs the loop after it and the copy facts there are the ones the stopped paths carried in.
// The skipped live paths only read the copy, so it is unnecessary on every path.
int copy_read_in_loop_after_stopped_only_limit_bad(const std::string& src,
                                                   int a,
                                                   int b,
                                                   int k,
                                                   bool c,
                                                   int n) {
  std::string held = src;
  if (c) {
    int x = 2;
    if (a == 0) {
      x = 1;
    }
    if (b == 0) {
      k = k + 1;
    }
    fail_many_when_one_bad(x, k);
    int total = 0;
    for (int i = 0; i < n; i++) {
      total += held.size();
    }
    return total;
  }
  return held.size();
}

// The callee's only spec stops, so no analysed path runs the loop after the call; the early return
// is the only live path, and it meets the stopped ones at the exit.
int copy_read_in_loop_after_stopped_only_callee_bad(const std::string& src,
                                                    int k,
                                                    int n) {
  std::string held = src;
  if (n <= 0) {
    return held.size();
  }
  deref_null_if_zero_then_spin(k);
  int total = 0;
  for (int i = 0; i < n; i++) {
    total += held.size();
  }
  return total;
}

// A live path runs the loop after the point that held only stopped paths, where the copy facts
// need not be stable (see the next test), so nothing is reported from that state.
struct FN_LoopAfterDeadBranch {
  void set_bad(std::string tok, Res* r, int n) {
    tok_ = tok;
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    for (int i = 0; i < n; i++) {
      use_res(r);
    }
  }
  std::string tok_;
};

// A live path runs the loop after that point and clears the copy on a pass the analysis does not
// unroll, so the copy facts out of the loop miss the write. Without the stopped paths, the same
// loop is reported.
int copy_cleared_on_late_pass_after_dead_branch_ok(const std::string& src,
                                                   Res* r,
                                                   int n) {
  std::string held = src;
  deref_when_null_bad(r);
  if (r != nullptr) {
    use_res(r);
  }
  int i = 0;
  while (i < n) {
    if (i == 3) {
      held.clear();
    }
    i++;
  }
  return held.size();
}

} // namespace stopped_branch
