/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An intermediate copy can become a move only if its source is not used again on any path after
// the copy. The analysis records the copy on one path and the uses of the source on others, so a
// copy made late, after a long prefix, used to see the uses on a shorter path as coming before it:
// the first of several by-value calls was reported although moving there empties the source for
// the calls that follow it.

namespace unnecessary_copy_source_used_on_other_path {

struct Handle {
  int* p;
  Handle();
  Handle(const Handle& other);
  Handle(Handle&& other);
  Handle& operator=(const Handle& other);
  ~Handle();
};

void work(int k);
void peek(const Handle& h);
void sink(Handle h);
void sink_flagged(bool flag, Handle h);

// fails exactly when [slow], so on the failing path the copy comes after the long prefix below
bool check(bool slow, Handle h) { return !slow; }

// moving into [check] would empty [t] for the two calls after it: only the last copy is reported
bool copied_again_after_shorter_path_bad(bool slow) {
  Handle t;
  if (slow) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
  }
  if (!check(slow, t)) {
    return false;
  }
  sink_flagged(true, t);
  sink(t);
  return true;
}

// the same source is read through a reference after the copy, so there is nothing to report
bool read_after_shorter_path_ok(bool slow) {
  Handle t;
  if (slow) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
  }
  if (!check(slow, t)) {
    return false;
  }
  peek(t);
  return true;
}

// the long prefix is on the passing path: the last copy is reported
bool copied_again_after_longer_path_bad(bool fast) {
  Handle t;
  if (fast) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
  }
  if (!check(!fast, t)) {
    return false;
  }
  sink_flagged(true, t);
  sink(t);
  return true;
}

// nothing uses [t] after the copy on any path, however long the prefix
bool not_used_after_long_prefix_bad(bool slow) {
  Handle t;
  if (slow) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
  }
  if (!check(slow, t)) {
    return false;
  }
  work(0);
  return true;
}

// [t] is read on the other branch only, which does not follow the copy
void read_on_other_branch_only_bad(bool b) {
  Handle t;
  if (b) {
    peek(t);
    work(0);
  } else {
    sink(t);
  }
}

// a read after the copy on the same path keeps the copy necessary
void read_after_copy_ok() {
  Handle t;
  sink(t);
  peek(t);
}

// the read after the copy is under a flag that is always false, so the copy is the last use
void read_under_false_flag_bad() {
  Handle t;
  int flag = 0;
  sink(t);
  if (flag) {
    peek(t);
  }
}

// only the paths that never made the copy read [t] afterwards
void read_only_where_not_copied_bad(bool take) {
  Handle t;
  if (take) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
    sink(t);
  }
  if (!take) {
    peek(t);
  }
}

// a closure reads [t] through its reference capture after the copy on the passing path
bool closure_read_after_shorter_path_ok(bool slow) {
  Handle t;
  auto read = [&t]() { peek(t); };
  if (slow) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
  }
  if (!check(slow, t)) {
    return false;
  }
  read();
  return true;
}

// Known limitation: the handler reads [t] after the copy, but Pulse does not follow the
// exception into the handler, so the read is never seen and the copy is reported.
bool FP_handler_read_after_copy_ok(bool slow) {
  Handle t;
  try {
    if (!check(slow, t)) {
      return false;
    }
    throw 0;
  } catch (...) {
    peek(t);
  }
  return true;
}

// [h] is a by-value parameter, which the frontend passes through a reference: copying it again
// reads the object, so only the last copy is reported
bool parameter_copied_again_after_shorter_path_bad(bool slow, Handle h) {
  if (slow) {
    work(1);
    work(2);
    work(3);
    work(4);
    work(5);
    work(6);
    work(7);
    work(8);
    work(9);
    work(10);
    work(11);
    work(12);
  }
  if (!check(slow, h)) {
    return false;
  }
  sink(h);
  return true;
}

// comparing a pointer to [t] reads the pointer only, which moving [t] leaves intact
bool pointer_compared_after_copy_bad() {
  Handle t;
  Handle* p = &t;
  sink(t);
  return p == nullptr;
}

void reset(Handle*& p) { p = nullptr; }

// resetting a pointer to [t] through a callee writes the pointer only
void pointer_reset_after_copy_bad() {
  Handle t;
  Handle* p = &t;
  sink(t);
  reset(p);
}

void peek_through(Handle* p) { peek(*p); }

// the callee reads [t] through the pointer after the copy, so the copy is necessary
void pointee_read_after_copy_ok() {
  Handle t;
  Handle* p = &t;
  sink(t);
  peek_through(p);
}

// the read is under a flag that is always false, and the states dropped at the branches after it
// had made the copy and passed the read already
void read_under_false_flag_then_branches_bad(
    bool a, bool b, bool c, bool d, bool e) {
  Handle t;
  int flag = 0;
  sink(t);
  if (flag) {
    peek(t);
  }
  if (a) {
    work(1);
  }
  if (b) {
    work(2);
  }
  if (c) {
    work(3);
  }
  if (d) {
    work(4);
  }
  if (e) {
    work(5);
  }
}

// as above with the read after the branches: the states dropped there had made the copy, and the
// flag is false in them as in the others, so the read that no state reaches does not count
void branches_then_read_under_false_flag_bad(
    bool a, bool b, bool c, bool d, bool e) {
  Handle t;
  int flag = 0;
  sink(t);
  if (a) {
    work(1);
  }
  if (b) {
    work(2);
  }
  if (c) {
    work(3);
  }
  if (d) {
    work(4);
  }
  if (e) {
    work(5);
  }
  if (flag) {
    peek(t);
  }
}

// Known limitation: the states dropped at the branches had not made the copy yet, and a read after
// it that no remaining state reaches could be one that they would have reached. That the flag is
// false in them too is not known, so the read counts and the copy is not reported.
void FN_branches_then_copy_then_read_under_false_flag_bad(
    bool a, bool b, bool c, bool d, bool e) {
  Handle t;
  int flag = 0;
  if (a) {
    work(1);
  }
  if (b) {
    work(2);
  }
  if (c) {
    work(3);
  }
  if (d) {
    work(4);
  }
  if (e) {
    work(5);
  }
  sink(t);
  if (flag) {
    peek(t);
  }
}

} // namespace unnecessary_copy_source_used_on_other_path
