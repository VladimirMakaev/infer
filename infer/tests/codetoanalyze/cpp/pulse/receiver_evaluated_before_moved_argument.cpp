/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// FROM C++17 ONWARDS, when a member call is written as recv_expr.f(args), the language evaluates
// the part of the expression naming the callee, including the object the call is made on, before
// it evaluates any argument. So an argument that empties the object the receiver was read from
// cannot invalidate a receiver that has already been produced.
//
// THE VERSION QUALIFIER IS LOAD-BEARING HERE, because this file is compiled twice. C++11 and
// C++14 do not order the object expression against the arguments, so a compiler is free to
// move-construct the by-value parameter -- emptying the owner -- before the receiver is read.
// The cpp/pulse suite compiles these sources as C++17 and the cpp/pulse-11 suite recompiles the
// very same sources as C++11, so both goldens record the same rows for OPPOSITE reasons: under
// C++17 the four FP_ cases are false positives, and under C++11 the order genuinely is unfixed
// and those same reports are legitimate. One source file feeds both suites, so no single name
// can be correct for both; the FP_ prefixes describe the C++17 reading, and this comment is what
// makes the C++11 reading explicit. Anyone later suppressing these reports must keep the C++11
// ones, which are real.
//
// Pulse currently reports a null dereference for that shape. The order is lost in the clang
// frontend rather than in the analysis: a by-value argument whose type has a non-trivial
// destructor needs an end-of-expression cleanup, so it is translated as a materialized
// temporary that claims a control-flow node of its own, and a child expression owning a node is
// sequenced ahead of every instruction that does not own one. The receiver's instructions never
// claim a node, so they run after the argument has already emptied the owner.
//
// The cases below pin that behaviour. The pair at the end is the one that explains it: two
// functions with identical bodies, differing only in whether the argument type declares a
// destructor. Only the one with a destructor reports.

#include <memory>
#include <utility>

namespace receiver_before_moved_argument {

struct Context;

struct Conn {
  int value;
  void destroyContext(std::unique_ptr<Context> p);
  void destroyTwo(std::unique_ptr<Context> a, std::unique_ptr<Context> b);
};

struct Context {
  Conn conn;
  Conn& connection() { return conn; }
};

void freeDestroy(Conn& c, std::unique_ptr<Context> p);

// The reported shape: the receiver is read from the owner, and the argument moves that same
// owner. Reports today. Under C++17 the receiver is already evaluated by then, so the report is
// wrong; under C++11, where the order is unfixed, the same report is correct.
void FP_receiver_then_moved_owner_ok(std::unique_ptr<Context> owned) {
  owned->connection().destroyContext(std::move(owned));
}

// The same operations with the receiver bound to a named reference first. Silent, because the
// receiver is now in a statement of its own and keeps its place in the order.
void receiver_hoisted_ok(std::unique_ptr<Context> owned) {
  Conn& c = owned->connection();
  c.destroyContext(std::move(owned));
}

// Control: no move, so nothing empties the owner.
void no_move_ok(std::unique_ptr<Context> owned) {
  owned->connection().destroyContext(nullptr);
}

// Control: the argument moves a different owner than the receiver was read from.
void moves_other_owner_ok(std::unique_ptr<Context> a, std::unique_ptr<Context> b) {
  a->connection().destroyContext(std::move(b));
}

// The owner is a fresh local rather than a parameter, so nothing about parameter nullability
// can explain the report. Still reports.
void FP_fresh_local_owner_ok() {
  std::unique_ptr<Context> owned(new Context());
  owned->connection().destroyContext(std::move(owned));
}

// Hoisted twin of the fresh-local case.
void fresh_local_owner_hoisted_ok() {
  std::unique_ptr<Context> owned(new Context());
  Conn& c = owned->connection();
  c.destroyContext(std::move(owned));
}

// Several arguments after the receiver; the receiver still precedes all of them.
void FP_receiver_then_two_moved_args_ok(std::unique_ptr<Context> owned,
                                        std::unique_ptr<Context> other) {
  owned->connection().destroyTwo(std::move(other), std::move(owned));
}

// NOT a false positive under ANY standard version, and kept here so the difference is on the
// record. As two arguments of one free function there is no rule fixing which is evaluated
// first, in C++17 just as in C++11, so the move really may happen before the other argument is
// read. The report is legitimate. This is the one case above that does not change meaning
// between the two suites.
void free_function_unordered_bad(std::unique_ptr<Context> owned) {
  freeDestroy(owned->connection(), std::move(owned));
}

// Positive control: a plain null dereference, so a silent run cannot pass as a clean one.
int manifest_null_bad() {
  Context* p = nullptr;
  return p->connection().value;
}

// Negative control: a member call on a fresh owner with no move anywhere.
int plain_member_call_ok() {
  std::unique_ptr<Context> owned(new Context());
  return owned->connection().value;
}

// The minimal pair that explains all of the above. Both owners empty their source when moved
// from and both are used identically; the only difference is the destructor.

struct Owned;
struct OwnerWithDtor;
struct OwnerNoDtor;

struct Target {
  int value;
  void takeWithDtor(OwnerWithDtor o);
  void takeNoDtor(OwnerNoDtor o);
};

struct Owned {
  Target target;
  Target& connection() { return target; }
};

struct OwnerWithDtor {
  Owned* p;
  explicit OwnerWithDtor(Owned* q) : p(q) {}
  OwnerWithDtor(OwnerWithDtor&& o) : p(o.p) { o.p = nullptr; }
  OwnerWithDtor(const OwnerWithDtor&) = delete;
  ~OwnerWithDtor() {}
  Owned* operator->() const { return p; }
};

struct OwnerNoDtor {
  Owned* p;
  explicit OwnerNoDtor(Owned* q) : p(q) {}
  OwnerNoDtor(OwnerNoDtor&& o) : p(o.p) { o.p = nullptr; }
  OwnerNoDtor(const OwnerNoDtor&) = delete;
  Owned* operator->() const { return p; }
};

// Argument type declares a destructor, so it is translated as a materialized temporary owning a
// node and is sequenced before the receiver. Reports.
void FP_moved_arg_type_has_destructor_ok(OwnerWithDtor owned) {
  owned->connection().takeWithDtor(static_cast<OwnerWithDtor&&>(owned));
}

// Identical body, argument type declares no destructor. Emitted inline in source order, so the
// receiver keeps its place and nothing is reported.
void moved_arg_type_without_destructor_ok(OwnerNoDtor owned) {
  owned->connection().takeNoDtor(static_cast<OwnerNoDtor&&>(owned));
}

} // namespace receiver_before_moved_argument
