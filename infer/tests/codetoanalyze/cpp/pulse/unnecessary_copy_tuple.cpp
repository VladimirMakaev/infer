/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>
#include <optional>
#include <tuple>
#include <utility>
#include <vector>

namespace tuple_cheap {

// not trivially copyable: its copy constructor may copy what [data] points to
struct Tracked {
  Tracked();
  Tracked(const Tracked& other);
  int* data;
  long size;
};

// Every member is trivially copyable, but these tuples are wider than 64 bits
// and hold a pointer, so only knowing that such a tuple is cheap to copy keeps
// them silent.
using Scalars = std::tuple<const int*, std::size_t>;
using Mixed = std::tuple<int, const char*, double>;
using WithTracked = std::tuple<int, Tracked>;
using WithVector = std::tuple<int, std::vector<int>, std::vector<int>>;
using PairOfScalars = std::pair<const int*, std::size_t>;

Scalars make_scalars();
Mixed make_mixed();
WithTracked make_with_tracked();
WithVector make_with_vector();
PairOfScalars make_pair_of_scalars();
std::vector<int> make_vector();

int consume_scalars(Scalars t);
int consume_mixed(Mixed t);
int consume_with_tracked(WithTracked t);
int consume_with_vector(WithVector t);
int consume_pair_of_scalars(PairOfScalars p);

int read_scalars(const Scalars& t);
int read_mixed(const Mixed& t);
int read_with_tracked(const WithTracked& t);
int read_with_vector(const WithVector& t);
int read_pair_of_scalars(const PairOfScalars& p);

// by-value parameters that are only read

int scalars_param_ok(Scalars t) { return read_scalars(t); }

int mixed_param_ok(Mixed t) { return read_mixed(t); }

int with_tracked_param_bad(WithTracked t) { return read_with_tracked(t); }

int with_vector_param_bad(WithVector t) { return read_with_vector(t); }

// the same rule as for std::pair, which was already known to be cheap
int pair_of_scalars_param_ok(PairOfScalars p) { return read_pair_of_scalars(p); }

// copying a reference member only copies an address
using Refs = std::tuple<std::vector<int>&, int>;
int read_refs(const Refs& t);
int refs_param_ok(Refs t) { return read_refs(t); }

// no size bound, as for std::pair and trivially copyable classes
using Large = std::tuple<int*, std::array<int, 16384>>;
using LargePair = std::pair<int*, std::array<int, 16384>>;
int read_large(const Large& t);
int read_large_pair(const LargePair& p);
int large_param_ok(Large t) { return read_large(t); }
int large_pair_param_ok(LargePair p) { return read_large_pair(p); }

// a local passed by value and never used again

int pass_scalars_ok() {
  Scalars t = make_scalars();
  return consume_scalars(t);
}

int pass_mixed_ok() {
  Mixed t = make_mixed();
  return consume_mixed(t);
}

int pass_with_tracked_bad() {
  WithTracked t = make_with_tracked();
  return consume_with_tracked(t);
}

int pass_with_vector_bad() {
  WithVector t = make_with_vector();
  return consume_with_vector(t);
}

int pass_pair_of_scalars_ok() {
  PairOfScalars p = make_pair_of_scalars();
  return consume_pair_of_scalars(p);
}

// a local duplicated into another local that is only read

int duplicate_scalars_ok() {
  Scalars t = make_scalars();
  Scalars dup = t;
  return read_scalars(dup);
}

int duplicate_with_tracked_bad() {
  WithTracked t = make_with_tracked();
  WithTracked dup = t;
  return read_with_tracked(dup);
}

int duplicate_with_vector_bad() {
  WithVector t = make_with_vector();
  WithVector dup = t;
  return read_with_vector(dup);
}

// Assigning a tuple runs each member's assignment, which can copy more than the
// member: a reference member assigns its referent...
using RvalueRefs = std::tuple<std::vector<int>&&, int>;
void consume_rvalue_refs(const RvalueRefs& t);

void assign_rvalue_refs_bad() {
  std::vector<int> from = make_vector();
  std::vector<int> to;
  RvalueRefs source(std::move(from), 1), target(std::move(to), 2);
  target = source;
  consume_rvalue_refs(target);
}

void assign_rvalue_refs_move_ok() {
  std::vector<int> from = make_vector();
  std::vector<int> to;
  RvalueRefs source(std::move(from), 1), target(std::move(to), 2);
  target = std::move(source);
  consume_rvalue_refs(target);
}

// ...and a trivially copyable class can prefer a template assignment to its
// copy assignment, which only accepts a non-const source
struct Proxy {
  std::vector<int>* value;
  explicit Proxy(std::vector<int>& v) : value(&v) {}
  Proxy(const Proxy&) = default;
  Proxy(Proxy&&) = default;
  Proxy& operator=(Proxy&) = default;

  const std::vector<int>& get() const& { return *value; }
  std::vector<int>&& get() && { return std::move(*value); }

  template <class T>
  Proxy& operator=(T&& other) {
    *value = std::forward<T>(other).get();
    return *this;
  }
};

using WithProxy = std::tuple<int, Proxy>;
void consume_with_proxy(const WithProxy& t);

void assign_proxy_bad() {
  std::vector<int> from = make_vector();
  std::vector<int> to;
  WithProxy source(1, Proxy(from)), target(2, Proxy(to));
  target = source;
  consume_with_proxy(target);
}

void assign_proxy_move_ok() {
  std::vector<int> from = make_vector();
  std::vector<int> to;
  WithProxy source(1, Proxy(from)), target(2, Proxy(to));
  target = std::move(source);
  consume_with_proxy(target);
}

// Assigning scalar members is cheap too, but assignments are not told apart by
// member type and stay reported.
int FP_assign_scalars_ok() {
  Scalars source = make_scalars();
  Scalars target = make_scalars();
  target = source;
  return read_scalars(target);
}

#if __cplusplus >= 201703L
// a structured binding copies the whole tuple
std::size_t structured_binding_scalars_ok() {
  Scalars t = make_scalars();
  auto [ptr, size] = t;
  return size;
}

std::size_t structured_binding_with_vector_bad() {
  WithVector t = make_with_vector();
  auto [n, v, w] = t;
  return v.size();
}

// Constructing an optional of another tuple type converts each member, and a
// trivially copyable member can convert by copying what it points to.
struct TransferRef {
  std::vector<int>* ptr;
  explicit TransferRef(std::vector<int>&& v) : ptr(&v) {}
  operator std::vector<int>() const& { return *ptr; }
  operator std::vector<int>() && { return std::move(*ptr); }
};

using Transferring = std::tuple<int, TransferRef>;
using OptionalOwning = std::optional<std::tuple<int, std::vector<int>>>;

void take_optional_owning(OptionalOwning o);
void take_optional_scalars(std::optional<Scalars> o);

void converting_lvalue_bad() {
  auto v = make_vector();
  Transferring source(0, TransferRef(std::move(v)));
  take_optional_owning(source);
}

void converting_rvalue_ok() {
  auto v = make_vector();
  Transferring source(0, TransferRef(std::move(v)));
  take_optional_owning(std::move(source));
}

// an optional of the tuple's own type only copies the members
void optional_of_scalars_ok() {
  Scalars t = make_scalars();
  take_optional_scalars(t);
}
#endif

} // namespace tuple_cheap
