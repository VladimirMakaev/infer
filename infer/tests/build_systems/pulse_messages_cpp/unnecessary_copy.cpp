/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <optional>
#include <string>
#include <vector>

struct A {
  std::vector<int> vec;
};

A& get_a_ref() {
  static A static_a;
  return static_a;
}

std::vector<int> copy_decl_bad() {
  auto cpy = get_a_ref(); // unnecessary copy, use a ref
  // call to copy constructor A::A(a, n$0)
  return cpy.vec;
}

void copy_assignment_bad(A source) {
  A c; // default constructor is called
  c = source; // copy assignment operator is called
}

class Test {
  A mem_a;

  void unnecessary_copy_moveable_bad(A&& a) { mem_a = a; }

  void intermediate_member_field_copy_bad() {
    A a;
    std::vector<A> singleton = {a};
  }
};

int get_size(A a) { return a.vec.size(); }

void unnecessary_intermediate_copy(const A& my_a) {
  // we are copying the argument my_a unnecessarily because get_size doesn't
  // have const A&
  get_size(my_a);
}

class MyValueOr {
  bool b;
  A& value;

 public:
  A value_or(const A& default_value) const {
    if (b) {
      return value;
    } else {
      return default_value;
    }
  }
};

void call_value_or_bad(const MyValueOr& c) {
  const static A f{};
  A g = c.value_or(f);
}

namespace ns {

template <typename X>
X creates_copy(X a) {
  return X{a};
}
} // namespace ns

void intermediate_copy_via_model_bad(A arr) {
  get_size(ns::creates_copy(
      arr)); // creates an intermediate copy (via model/unknown)
}

void get_optional_value(std::optional<A> x) {}

void call_get_optional_value_bad(A x) {
  x.vec[0] = 42;
  get_optional_value(x);
}

class UnMovable {
 public:
  std::vector<int> vec_;
  // by defining a destructor but no move constructor, there is no
  // auto-generated move constructor
  ~UnMovable() = default;

  void unnecessary_copy_assignment_const_bad(const std::vector<int> vec) {
    vec_ = vec;
  }
};

void call_by_value(UnMovable arg){};

void no_move_intermediate_bad(UnMovable unmovable) {
  call_by_value(
      std::move(unmovable)); // we can't suggest moving here since UnMovable
                             // doesn't have move constructor
}

class ConstTest {
  A test_field;

  int unnecessary_copy_intermediate_const_bad(const A my_a) {
    return get_size(my_a);
  }

  int unnecessary_copy_intermediate_const_move_bad(const A my_a) {
    return get_size(std::move(my_a));
  }

  void unnecessary_copy_assignment_const_move_bad(const A my_a) {
    test_field = std::move(my_a);
  }
};

template <typename X>
class MyValueOr2 {
  bool b;
  X& value;

 public:
  X value_or(const X& default_value) const {
    if (b) {
      return value;
    } else {
      return default_value;
    }
  }
};

void call_value_or2_bad(const MyValueOr2<A>& c) {
  const static A f{};
  A g = c.value_or(f);
}

class Vec {
 public:
  const std::vector<int>& get_const_ref() const { return vec; }

 private:
  std::vector<int> vec;
};

void call_get_const_ref_bad(const Vec& v) { auto x = v.get_const_ref(); }

int read_a(const A& a);

void copy_from_local_bad() {
  A x;
  x.vec.push_back(1);
  A y = x;
  read_a(y);
}

struct Res;
void res_acquire(Res* r);
void res_release(Res* r);

// declaring the copy operations and the destructor leaves the class without
// move operations, so `std::move` on it still copies
class CopyOnlyRes {
 public:
  CopyOnlyRes() : r_(nullptr) {}
  CopyOnlyRes(const CopyOnlyRes& other) : r_(nullptr) { *this = other; }
  ~CopyOnlyRes() { reset(nullptr); }
  CopyOnlyRes& operator=(const CopyOnlyRes& other) {
    if (this != &other) {
      res_acquire(other.r_);
      reset(other.r_);
    }
    return *this;
  }

 private:
  void reset(Res* r) {
    if (r_) {
      res_release(r_);
    }
    r_ = r;
  }
  Res* r_;
};

// the same class with move operations
class MovableRes {
 public:
  MovableRes() : r_(nullptr) {}
  MovableRes(const MovableRes& other) : r_(nullptr) { *this = other; }
  MovableRes(MovableRes&& other) noexcept : r_(other.r_) { other.r_ = nullptr; }
  ~MovableRes() { reset(nullptr); }
  MovableRes& operator=(const MovableRes& other) {
    if (this != &other) {
      res_acquire(other.r_);
      reset(other.r_);
    }
    return *this;
  }
  MovableRes& operator=(MovableRes&& other) noexcept {
    reset(other.r_);
    other.r_ = nullptr;
    return *this;
  }

 private:
  void reset(Res* r) {
    if (r_) {
      res_release(r_);
    }
    r_ = r;
  }
  Res* r_;
};

// the move is already written, so the message names the type and the remedy
// left: adding move operations to it
class MovedIntoMemberNoMove_Bad {
  CopyOnlyRes res_;

 public:
  explicit MovedIntoMemberNoMove_Bad(CopyOnlyRes res) : res_(std::move(res)) {}
};

class CopiedIntoMemberNoMove_Bad {
  CopyOnlyRes res_;

 public:
  explicit CopiedIntoMemberNoMove_Bad(CopyOnlyRes res) : res_(res) {}
};

// a movable type is told to move
class CopiedIntoMemberMovable_Bad {
  MovableRes res_;

 public:
  explicit CopiedIntoMemberMovable_Bad(MovableRes res) : res_(res) {}
};

class MovedIntoMemberMovable_Ok {
  MovableRes res_;

 public:
  explicit MovedIntoMemberMovable_Ok(MovableRes res) : res_(std::move(res)) {}
};

// A reference member or a pointee reached through the result of `std::move` is
// an lvalue: it is copied even if its type has move operations, so the message
// does not blame the type.
struct ResRefs {
  CopyOnlyRes& ref;
  CopyOnlyRes* ptr;
  explicit ResRefs(CopyOnlyRes& r) : ref(r), ptr(&r) {}
};

class MovedRefMemberIntoMember_Bad {
  CopyOnlyRes res_;

 public:
  explicit MovedRefMemberIntoMember_Bad(ResRefs refs)
      : res_(std::move(refs).ref) {}
};

void take_copy_only(CopyOnlyRes res);

void moved_ref_member_into_callee_bad(ResRefs refs) {
  take_copy_only(std::move(refs).ref);
}

void moved_pointee_into_callee_bad(ResRefs refs) {
  take_copy_only(*std::move(refs).ptr);
}

// Copying a derived object into its base copies with the base's copy
// operation, so the message does not name the derived type.
class DerivedRes : public CopyOnlyRes {
 public:
  DerivedRes() = default;
  DerivedRes(const DerivedRes& other) : CopyOnlyRes(other) {}
};

class SlicedIntoMember_Bad {
  CopyOnlyRes res_;

 public:
  explicit SlicedIntoMember_Bad(DerivedRes res) : res_(std::move(res)) {}
};

void sliced_into_callee_bad(DerivedRes res) { take_copy_only(std::move(res)); }

// The frontend drops a cast to an lvalue reference, so these look like copies
// of the `std::move` result itself; the remedy is only stated conditionally.
void moved_then_const_cast_bad(CopyOnlyRes res) {
  take_copy_only(static_cast<const CopyOnlyRes&>(std::move(res)));
}

void moved_then_lvalue_cast_bad(CopyOnlyRes res) {
  take_copy_only(const_cast<CopyOnlyRes&>(
      static_cast<const CopyOnlyRes&>(std::move(res))));
}

void moved_into_explicit_construction_bad(CopyOnlyRes res) {
  take_copy_only(CopyOnlyRes(std::move(res)));
}

// An assignment through a cast to the base runs the base's copy assignment on
// the derived object, so the message does not name the derived type. No
// assignment gets the message that names the type.
class PlainCopyOnlyRes {
 public:
  PlainCopyOnlyRes() = default;
  PlainCopyOnlyRes(const PlainCopyOnlyRes& other) : r_(other.r_) {
    res_acquire(r_);
  }
  PlainCopyOnlyRes& operator=(const PlainCopyOnlyRes& other) {
    res_acquire(other.r_);
    res_release(r_);
    r_ = other.r_;
    return *this;
  }
  ~PlainCopyOnlyRes() { res_release(r_); }

 private:
  Res* r_ = nullptr;
};

class PlainDerivedRes : public PlainCopyOnlyRes {
 public:
  PlainDerivedRes() = default;
  PlainDerivedRes(const PlainDerivedRes& other) : PlainCopyOnlyRes(other) {}
};

class AssignedThroughBaseIntoMember_Bad {
  PlainDerivedRes res_;

 public:
  void set(PlainDerivedRes res) {
    static_cast<PlainCopyOnlyRes&>(res_) = std::move(res);
  }
};

// Each base of an aggregate is initialised by the base's own constructor, with
// the aggregate as the object. From a moved object of the aggregate's own type,
// the base's copy constructor copies the base part, so the message does not
// name the aggregate.
struct AggRes : PlainCopyOnlyRes {
  int extra;
  ~AggRes() {}
};

class AggBaseFromSameIntoMember_Bad {
  AggRes res_;

 public:
  explicit AggBaseFromSameIntoMember_Bad(AggRes res)
      : res_{std::move(res), 1} {}
};

// from a moved object of the base's own type, the message names the base
class AggBaseFromBaseIntoMember_Bad {
  AggRes res_;

 public:
  explicit AggBaseFromBaseIntoMember_Bad(PlainCopyOnlyRes res)
      : res_{std::move(res), 1} {}
};
