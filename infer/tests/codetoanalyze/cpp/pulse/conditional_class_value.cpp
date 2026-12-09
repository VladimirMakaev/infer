/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A class-typed conditional `c ? x : T()` initializes its result object
// directly from the branch that is taken: `x` through the copy constructor,
// `T()` by value-initialization. Nothing copies the result object member by
// member afterwards, so the members that the branch's constructor leaves alone
// are not read.

namespace conditional_class_value {

// A map-like class whose copy constructor leaves the storage alone, like a
// constructor model that writes other state only.
struct Table {
  Table() : chunks_(nullptr), values_(nullptr), size_(0) {}
  Table(const Table& other) : size_(other.size_) {}
  ~Table() {}

 private:
  void* chunks_;
  void* values_;
  int size_;
};

struct TwoMaps {
  Table first;
  Table second;
};

void consume_value(TwoMaps maps);
void consume_ref(const TwoMaps& maps);
TwoMaps make_maps();

void copy_or_empty_by_value_ok(const TwoMaps* maps) {
  consume_value(maps != nullptr ? *maps : TwoMaps());
}

void copy_or_copy_by_value_ok(bool b, const TwoMaps& x, const TwoMaps& y) {
  consume_value(b ? TwoMaps(x) : TwoMaps(y));
}

void call_or_empty_by_value_ok(bool b) {
  consume_value(b ? make_maps() : TwoMaps());
}

void nested_copy_or_empty_by_value_ok(bool b1,
                                      bool b2,
                                      const TwoMaps& x,
                                      const TwoMaps& y) {
  consume_value(b1 ? x : b2 ? y : TwoMaps());
}

// both branches are lvalues: the conditional is an lvalue, copied once into the
// parameter
void lvalue_conditional_by_value_ok(bool b,
                                    const TwoMaps& x,
                                    const TwoMaps& y) {
  consume_value(b ? x : y);
}

void copy_or_empty_by_ref_ok(const TwoMaps* maps) {
  consume_ref(maps != nullptr ? *maps : TwoMaps());
}

void copy_only_by_value_ok(const TwoMaps& maps) { consume_value(maps); }

void empty_only_by_value_ok() { consume_value(TwoMaps()); }

// the constructors leave the cache alone on purpose
struct Memo {
  int value;
  mutable int cache;
  mutable bool has_cache;
  Memo() : value(0), has_cache(false) {}
  Memo(const Memo& other) : value(other.value), has_cache(false) {}
  ~Memo() {}
  int get() const {
    if (!has_cache) {
      cache = value * 2;
      has_cache = true;
    }
    return cache;
  }
};

int get_value(Memo memo) { return memo.get(); }

int copy_or_default_memo_ok(const Memo* memo) {
  return get_value(memo != nullptr ? *memo : Memo());
}

// the default constructor really leaves `unset` uninitialized
struct Partial {
  int set;
  int unset;
  Partial() : set(0) {}
  ~Partial() {}
};

int read_unset(Partial partial) { return partial.unset; }

int read_set(Partial partial) { return partial.set; }

int default_only_read_in_callee_bad() { return read_unset(Partial()); }

int copy_or_default_read_in_callee_bad(const Partial* partial) {
  return read_unset(partial != nullptr ? *partial : Partial());
}

int copy_or_default_read_set_in_callee_ok(const Partial* partial) {
  return read_set(partial != nullptr ? *partial : Partial());
}

int copy_or_default_read_in_caller_bad(const Partial* partial) {
  Partial local = partial != nullptr ? *partial : Partial();
  return local.unset;
}

// the same without a destructor to run
struct TrivialPartial {
  int set;
  int unset;
  TrivialPartial() : set(0) {}
};

int read_trivial_unset(TrivialPartial partial) { return partial.unset; }

// A temporary of a class without a destructor to run gets no lifetime start, so
// the members its constructor leaves alone are not tracked as uninitialized.
// Before C++17 the conditional initializes a materialized temporary instead,
// which has one, so the read is reported there.
int FN_copy_or_default_trivial_read_in_callee_bad(
    const TrivialPartial* partial) {
  return read_trivial_unset(partial != nullptr ? *partial : TrivialPartial());
}

// explicit copies in the arms are still reported as unnecessary
struct CopyOnly {
  struct Payload {
    int values[128];
  };
  const int* p;
  Payload payload;
  CopyOnly() : p(nullptr), payload{} {}
  CopyOnly(const CopyOnly& other) : p(other.p), payload(other.payload) {}
  ~CopyOnly() {}
};

void take_copy_only(CopyOnly value);
void take_copy_only_ref(const CopyOnly& value);

void discard_explicit_copies_bad(bool b) {
  CopyOnly x;
  CopyOnly y;
  (void)(b ? CopyOnly(x) : CopyOnly(y));
}

void discard_no_copy_ok(bool b) {
  CopyOnly x;
  CopyOnly y;
  (void)(b ? x : y);
}

void explicit_copies_by_value_bad(bool b) {
  CopyOnly x;
  CopyOnly y;
  take_copy_only(b ? CopyOnly(x) : CopyOnly(y));
}

void no_copy_by_ref_ok(bool b) {
  CopyOnly x;
  CopyOnly y;
  take_copy_only_ref(b ? x : y);
}

} // namespace conditional_class_value
