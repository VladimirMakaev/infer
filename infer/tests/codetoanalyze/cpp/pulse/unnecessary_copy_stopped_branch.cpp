/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>
#include <string>
#include <vector>

// A path that stops (an error in a callee, a null test after a dereference) is
// carried, without being executed, to every later node, including both sides of
// every later branch. A branch side that no live path can take then holds only
// stopped paths. Its non-disjunctive state must not make the join after the
// branch forget the copies tracked on the live paths.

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
void check_unknown(Res* r); // unknown

// helpers that stop on one path

void deref_when_null_bad(Res* r) {
  if (r == nullptr) {
    Res* none = nullptr;
    none->v = 1;
  }
}

void abort_when_null(Res* r) {
  if (r == nullptr) {
    abort();
  }
}

void abort_or_deref_when_null_bad(Res* r, int mode) {
  if (r == nullptr) {
    if (mode != 0) {
      abort();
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

// the callee stops when [r] is null; the test after it is taken only by that
// stopped path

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
    {
      NullCheckingGuard g{r};
    }
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

// two shared pointers copied into members, then a destructor that stops on a
// null pointer, then a test of that pointer. FN: the paths of the two
// assignments exceed the disjunct limit, and since paths that could still run
// were dropped before the test, its null side keeps the cautious state although
// those paths would stop in the destructor.
struct SharedFieldsThenFailingDestructor {
  void FN_set_bad(std::shared_ptr<Sink> a, std::shared_ptr<Sink> b, Res* r) {
    a_ = a;
    b_ = b;
    {
      NullCheckingGuard g{r};
    }
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::shared_ptr<Sink> a_;
  std::shared_ptr<Sink> b_;
};

// the copy is made after the branch
struct CopyAfterDeadBranch {
  void set_bad(std::string tok, Res* r) {
    deref_when_null_bad(r);
    if (r != nullptr) {
      use_res(r);
    }
    tok_ = tok;
  }
  std::string tok_;
};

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

// the callee stops on an integer value; the true side is taken only by that
// stopped path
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

// a null test after a dereference: only a latent invalid access takes the null
// side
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

// the same, with a stopped path from a call on another pointer
struct TestAfterDereferenceAndFailingCall {
  void set_bad(std::string tok, Res* r, Res* other) {
    tok_ = tok;
    r->v = 0;
    deref_when_null_bad(other);
    if (r != nullptr) {
      use_res(r);
    }
  }
  std::string tok_;
};

// controls: reported before and after

// an exit-only side already keeps the other side's state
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

// an unknown callee: no stopped path at all
struct UnknownCalleeThenTest {
  void set_bad(std::string tok, Res* r) {
    tok_ = tok;
    check_unknown(r);
    if (r != nullptr) {
      use_res(r);
    }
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

// every path stops after the copy: no copy is reported, only the null
// dereference
void null_dereference_after_copy_bad(std::string tok, Res* r) {
  std::string copy = tok;
  r = nullptr;
  touch(r);
  use_str(copy);
}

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

// The two [x == 1] paths fill the disjunct limit at the call with stopped
// results before the two live [x == 2] paths run, so those are dropped and the
// nodes after the call hold only stopped paths although live ones go through
// them, reading the source. Those nodes must not vouch for what the live paths
// would have done: the copy is needed on them.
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

// nineteen stopped paths (k == 0..18) and a normal return: the whole disjunct
// limit
void fail_nineteen_bad(int k) {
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
  if (k == 12) {
    none->v = 12;
  }
  if (k == 13) {
    none->v = 13;
  }
  if (k == 14) {
    none->v = 14;
  }
  if (k == 15) {
    none->v = 15;
  }
  if (k == 16) {
    none->v = 16;
  }
  if (k == 17) {
    none->v = 17;
  }
  if (k == 18) {
    none->v = 18;
  }
}

// The call fills the disjunct limit with the results of one of the two live
// paths, so the other one is dropped there. The branch after the call is then
// taken only by stopped paths, although the dropped live path goes through it
// and reads the source. Two variants, as which live path the limit keeps
// depends on the order of the paths.
struct LiveSurvivesTheLimitA {
  void set_ok(std::string tok, int a, int k) {
    tok_ = tok;
    int tag = 1;
    if (a == 0) {
      tag = 2;
    }
    fail_nineteen_bad(k);
    if (tag == 2) {
      use_str(tok);
    }
  }
  std::string tok_;
};

struct LiveSurvivesTheLimitB {
  void set_ok(std::string tok, int a, int k) {
    tok_ = tok;
    int tag = 2;
    if (a == 0) {
      tag = 1;
    }
    fail_nineteen_bad(k);
    if (tag == 2) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// control: no path reads the source
struct LiveSurvivesTheLimitNoRead {
  void set_bad(std::string tok, int a, int k) {
    tok_ = tok;
    int tag = 2;
    if (a == 0) {
      tag = 1;
    }
    fail_nineteen_bad(k);
  }
  std::string tok_;
};

// The stopped paths fill the loop head, so the path that runs the body once is
// left out there, and only stopped paths take the branch after the loop that it
// would read the source on.
struct LoopHeadAtTheLimit {
  void set_ok(std::string tok, int n, int k) {
    tok_ = tok;
    fail_nineteen_bad(k);
    int i = 0;
    while (i < n) {
      i = i + 1;
    }
    if (i >= 1) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// control: no path reads the source
struct LoopHeadAtTheLimitNoRead {
  void set_bad(std::string tok, int n, int k) {
    tok_ = tok;
    fail_nineteen_bad(k);
    int i = 0;
    while (i < n) {
      i = i + 1;
    }
  }
  std::string tok_;
};

// the same loop without the stopped paths: the source is read on a live path
struct LoopWithoutStoppedPaths {
  void set_ok(std::string tok, int n) {
    tok_ = tok;
    int i = 0;
    while (i < n) {
      i = i + 1;
    }
    if (i >= 1) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// twenty normal results: k + 1 for k == 0..18, 0 otherwise
int pick(int k) {
  if (k == 0) {
    return 1;
  }
  if (k == 1) {
    return 2;
  }
  if (k == 2) {
    return 3;
  }
  if (k == 3) {
    return 4;
  }
  if (k == 4) {
    return 5;
  }
  if (k == 5) {
    return 6;
  }
  if (k == 6) {
    return 7;
  }
  if (k == 7) {
    return 8;
  }
  if (k == 8) {
    return 9;
  }
  if (k == 9) {
    return 10;
  }
  if (k == 10) {
    return 11;
  }
  if (k == 11) {
    return 12;
  }
  if (k == 12) {
    return 13;
  }
  if (k == 13) {
    return 14;
  }
  if (k == 14) {
    return 15;
  }
  if (k == 15) {
    return 16;
  }
  if (k == 16) {
    return 17;
  }
  if (k == 17) {
    return 18;
  }
  if (k == 18) {
    return 19;
  }
  return 0;
}

// Seventeen stopped paths enter the loop. The first visit of the call applies
// only the result 0 (m == 100) and leaves its post with 18 disjuncts. On the
// second visit the call has room for 2 of the 20 results of [pick(j)], so the
// results it does not apply include the only one that reads the source, and
// only stopped paths take that branch.
struct SummaryBudgetOnRevisit {
  void set_ok(std::string tok, int j, int k) {
    tok_ = tok;
    if (k >= 17) {
      return;
    }
    fail_nineteen_bad(k);
    int m = 100;
    int i = 0;
    while (i < 2) {
      int r = pick(m);
      if (r == 9) {
        use_str(tok);
      }
      if (r != 0) {
        return;
      }
      m = j;
      i = i + 1;
    }
  }
  std::string tok_;
};

// control: the call runs out of room the same way and no path reads the source
struct SummaryBudgetNoRead {
  void set_bad(std::string tok, int n, int j, int k) {
    tok_ = tok;
    if (k >= 17) {
      return;
    }
    fail_nineteen_bad(k);
    int m = 100;
    int i = 0;
    while (i < n) {
      pick(m);
      m = j;
      i = i + 1;
    }
  }
  std::string tok_;
};

// two normal results, 1 when [a == 0] and 2 otherwise, each followed by the
// stopped paths of [fail_nineteen_bad]: the call fills the disjunct limit with
// the paths of one result and drops the other, here the result 2
int choose(int a, int k) {
  int tag = 2;
  if (a == 0) {
    tag = 1;
  }
  fail_nineteen_bad(k);
  return tag;
}

// The summary of [choose] lacks the result 2 that the limit dropped, so only
// stopped paths take the branch on it, although that result reads the source
// there. The summary must tell its callers that a result was left out.
struct CalleeDroppedResultReadOnIt {
  void set_ok(std::string tok, int a, int k) {
    tok_ = tok;
    int tag = choose(a, k);
    if (tag == 2) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// the result the summary kept reads the source
struct CalleeDroppedResultReadOnKept {
  void set_ok(std::string tok, int a, int k) {
    tok_ = tok;
    int tag = choose(a, k);
    if (tag == 1) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// control: no path reads the source
struct CalleeDroppedResultNoRead {
  void set_bad(std::string tok, int a, int k) {
    tok_ = tok;
    choose(a, k);
  }
  std::string tok_;
};

// each element appends a digit to [g_num]: 1 to 4, or 5 otherwise
int g_num;

struct Digit {
  int m;
  ~Digit() {
    if (m == 1) {
      g_num = g_num * 10 + 1;
    } else if (m == 2) {
      g_num = g_num * 10 + 2;
    } else if (m == 3) {
      g_num = g_num * 10 + 3;
    } else if (m == 4) {
      g_num = g_num * 10 + 4;
    } else {
      g_num = g_num * 10 + 5;
    }
  }
};

void fail_on_11_or_22_bad(int s) {
  Res* none = nullptr;
  if (s == 11) {
    none->v = 11;
  }
  if (s == 22) {
    none->v = 22;
  }
}

// Disposing the two elements forks on the five outcomes of each destructor: 25
// paths, of which the model keeps 20, so it must record the others as the limit
// between nodes does. Each path has its own number; in the order the model goes
// through them, the paths left out are those where the element disposed first
// appended 1 (11 to 15), and only stopped paths take the branch on them.
struct VectorCleanupOverTheLimit {
  void set_ok(std::string tok, int a, int b) {
    tok_ = tok;
    g_num = 0;
    {
      std::vector<Digit> v(2);
      v[0].m = a;
      v[1].m = b;
    }
    fail_on_11_or_22_bad(g_num);
    if (g_num > 10) {
      if (g_num < 16) {
        use_str(tok);
      }
    }
  }
  std::string tok_;
};

// control: no path reads the source
struct VectorCleanupNoRead {
  void set_bad(std::string tok, int a, int b) {
    tok_ = tok;
    g_num = 0;
    {
      std::vector<Digit> v(2);
      v[0].m = a;
      v[1].m = b;
    }
    fail_on_11_or_22_bad(g_num);
  }
  std::string tok_;
};

// sixteen stopped paths (k == 0..15) and a normal return
void fail_sixteen_bad(int k) {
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
  if (k == 12) {
    none->v = 12;
  }
  if (k == 13) {
    none->v = 13;
  }
  if (k == 14) {
    none->v = 14;
  }
  if (k == 15) {
    none->v = 15;
  }
}

// The sixteen stopped paths and the states for i == 0..3 fill the loop head.
// The state for i == 4 reaches it on the visit after the widening cutoff, where
// joining it with the full head drops it, so only stopped paths take the branch
// after the loop that it would read the source on.
struct LoopJoinDropAfterTheCutoff {
  void set_ok(std::string tok, int n, int k) {
    tok_ = tok;
    fail_sixteen_bad(k);
    int i = 0;
    while (i < n) {
      i = i + 1;
    }
    if (i >= 4) {
      use_str(tok);
    }
  }
  std::string tok_;
};

// control: no path reads the source
struct LoopJoinDropNoRead {
  void set_bad(std::string tok, int n, int k) {
    tok_ = tok;
    fail_sixteen_bad(k);
    int i = 0;
    while (i < n) {
      i = i + 1;
    }
  }
  std::string tok_;
};

// A live path that stops at an error found in the branch itself keeps the
// previous, cautious state: only a branch side that no live path takes is left
// out of the join.
struct CopyThenErrorInBranch {
  void FN_set_bad(std::string tok, int mode) {
    tok_ = tok;
    if (mode == 3) {
      Res* none = nullptr;
      none->v = 1;
    }
  }
  std::string tok_;
};

// The same when the error is in the condition: the frontend loads it in the
// node of each branch side, before the test, and the path with [p == nullptr]
// stops on that load. Unlike a path that only the test refutes, as in
// [TestAfterDereference], it keeps the cautious state, so the copy that the
// live path never reads is not reported.
struct LoadStopsInCondition {
  void FN_set_bad(std::string tok, bool c) {
    tok_ = tok;
    int zero = 0;
    int* p = c ? &zero : nullptr;
    if (*p) {
      use_str(tok);
    }
  }
  std::string tok_;
};

} // namespace stopped_branch
