/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>

namespace unnecessary_copy_exiting_base {

struct Resource {
  int x;
};

// Each derived constructor below copies `res` into the by-value parameter of
// its base and never uses it again, so the copy can be a move. Whether the
// base's constructor body is known depends on which translation units share
// the results directory, and once it is known to never return the derived
// constructor has no normal exit. The report must not depend on that, however
// the base stops.

// the unit defining this constructor is not analysed
struct DeclaredBase {
  std::shared_ptr<Resource> res_;
  DeclaredBase(std::shared_ptr<Resource> res);
};

struct ExitingBase {
  std::shared_ptr<Resource> res_;
  ExitingBase(std::shared_ptr<Resource> res) : res_(std::move(res)) {
    std::exit(1);
  }
};

struct ThrowingBase {
  std::shared_ptr<Resource> res_;
  ThrowingBase(std::shared_ptr<Resource> res) : res_(std::move(res)) {
    throw 1;
  }
};

struct ExitOrAbortBase {
  std::shared_ptr<Resource> res_;
  ExitOrAbortBase(std::shared_ptr<Resource> res) : res_(std::move(res)) {
    if (!res_) {
      std::exit(1);
    }
    std::abort();
  }
};

struct AbortingBase {
  std::shared_ptr<Resource> res_;
  AbortingBase(std::shared_ptr<Resource> res) : res_(std::move(res)) {
    std::abort();
  }
};

struct CopyIntoDeclaredBase_bad : DeclaredBase {
  CopyIntoDeclaredBase_bad(std::shared_ptr<Resource> res) : DeclaredBase(res) {}
};

struct CopyIntoExitingBase_bad : ExitingBase {
  CopyIntoExitingBase_bad(std::shared_ptr<Resource> res) : ExitingBase(res) {}
};

struct CopyIntoThrowingBase_bad : ThrowingBase {
  CopyIntoThrowingBase_bad(std::shared_ptr<Resource> res) : ThrowingBase(res) {}
};

struct CopyIntoExitOrAbortBase_bad : ExitOrAbortBase {
  CopyIntoExitOrAbortBase_bad(std::shared_ptr<Resource> res)
      : ExitOrAbortBase(res) {}
};

struct CopyIntoAbortingBase_bad : AbortingBase {
  CopyIntoAbortingBase_bad(std::shared_ptr<Resource> res) : AbortingBase(res) {}
};

struct MoveIntoExitingBase_ok : ExitingBase {
  MoveIntoExitingBase_ok(std::shared_ptr<Resource> res)
      : ExitingBase(std::move(res)) {}
};

void read_resource(const std::shared_ptr<Resource>& res);

// `res` is read after the base initialiser, so the copy cannot become a move
struct UsedAfterExitingBase_ok : ExitingBase {
  UsedAfterExitingBase_ok(std::shared_ptr<Resource> res) : ExitingBase(res) {
    read_resource(res);
  }
};

// the same outside a constructor: the intermediate is the by-value argument of
// a callee that exits
void exiting_consume(std::shared_ptr<Resource> res) { std::exit(res ? 0 : 1); }

void copy_into_exiting_callee_bad(std::shared_ptr<Resource> res) {
  exiting_consume(res);
}

void copy_into_exiting_callee_used_after_ok(std::shared_ptr<Resource> res) {
  exiting_consume(res);
  read_resource(res);
}

// testing the source through a const member function hands nothing out
void checked_then_copied_into_exiting_callee_bad(std::shared_ptr<Resource> res) {
  if (!res) {
    std::abort();
  }
  exiting_consume(res);
}

void returning_consume(std::shared_ptr<Resource> res);

// the source is read after the copy through a reference bound before it, so
// the copy cannot become a move
void alias_read_after_copy_ok(std::shared_ptr<Resource> res) {
  const std::shared_ptr<Resource>& alias = res;
  returning_consume(res);
  std::exit(alias ? 0 : 1);
}

void throwing_consume(std::shared_ptr<Resource> res) { throw(res ? 0 : 1); }

void copy_into_throwing_callee_bad(std::shared_ptr<Resource> res) {
  throwing_consume(res);
}

// the handler reads the source after the copy was thrown out of
void catch_reads_source_ok(std::shared_ptr<Resource> res) {
  try {
    throwing_consume(res);
  } catch (int) {
    std::exit(res ? 0 : 1);
  }
  std::exit(2);
}

struct ReadsOnUnwind {
  const std::shared_ptr<Resource>& source;
  ~ReadsOnUnwind() {
    if (!source) {
      std::exit(1);
    }
  }
};

// the destructor run while the exception unwinds reads the source
void unwind_reads_source_ok(std::shared_ptr<Resource> res) {
  ReadsOnUnwind guard{res};
  throwing_consume(res);
}

const std::shared_ptr<Resource>& same(const std::shared_ptr<Resource>& res);

// a reference returned by a call may be the source itself
void alias_returned_by_call_ok(std::shared_ptr<Resource> res) {
  const std::shared_ptr<Resource>& alias = same(res);
  returning_consume(res);
  std::exit(alias ? 0 : 1);
}

// Moving from a source that a method or a copy constructor has handed out
// changes what the other name reads.

static const std::shared_ptr<Resource>* observed;

struct Box {
  std::shared_ptr<Resource> value;
  const std::shared_ptr<Resource>& member() const { return value; }
  void get_out(const std::shared_ptr<Resource>*& out) const { out = &value; }
};

void throws_box(Box box) { throw(box.value ? 1 : 2); }

void receiver_ref_ok(Box box) {
  const std::shared_ptr<Resource>& alias = box.member();
  try {
    throws_box(box);
  } catch (int) {
    std::exit(alias ? 0 : 1);
  }
  std::exit(2);
}

void receiver_out_ok(Box box) {
  const std::shared_ptr<Resource>* alias = nullptr;
  box.get_out(alias);
  try {
    throws_box(box);
  } catch (int) {
    std::exit(*alias ? 0 : 1);
  }
  std::exit(2);
}

struct PublishesCopySource {
  std::shared_ptr<Resource> value;
  PublishesCopySource(const PublishesCopySource& source) : value(source.value) {
    observed = &source.value;
  }
};

void throws_publishing(PublishesCopySource box) { throw(box.value ? 1 : 2); }

void copy_ctor_leaks_ok(PublishesCopySource box) {
  try {
    throws_publishing(box);
  } catch (int) {
    std::exit(*observed ? 0 : 1);
  }
  std::exit(2);
}

void exits_reading_observed(PublishesCopySource box) {
  std::exit(box.value && *observed ? 0 : 1);
}

// the same without a handler: the callee reads the source through the address
// the copy constructor published
void copy_ctor_leaks_before_exit_ok(PublishesCopySource box) {
  exits_reading_observed(box);
}

// Moving can end the life of what the source owns earlier, before a handler or
// a destructor run by the unwinding observes it.

static bool destroyed;

struct Tracked {
  ~Tracked() { destroyed = true; }
};

void drop_and_throw(std::shared_ptr<Tracked> value) {
  value.reset();
  throw 1;
}

void observe_lifetime_on_throw_ok(std::shared_ptr<Tracked> value) {
  try {
    drop_and_throw(value);
  } catch (int) {
    std::exit(destroyed ? 1 : 0);
  }
  std::exit(2);
}

struct ObservesLifetime {
  ~ObservesLifetime() { std::exit(destroyed ? 1 : 0); }
};

void observe_unwinding_ok(std::shared_ptr<Tracked> value) {
  ObservesLifetime guard;
  drop_and_throw(value);
}

} // namespace unnecessary_copy_exiting_base
