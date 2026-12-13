/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// no headers: the [std::move] that the checker recognises, declared here
namespace std {
template <class T>
struct remove_reference {
  typedef T type;
};
template <class T>
struct remove_reference<T&> {
  typedef T type;
};
template <class T>
struct remove_reference<T&&> {
  typedef T type;
};
template <class T>
typename remove_reference<T>::type&& move(T&& t) noexcept {
  return static_cast<typename remove_reference<T>::type&&>(t);
}
} // namespace std

namespace unnecessary_copy_no_move_member {

struct Res;
void res_acquire(Res* r);
void res_release(Res* r);

// Declaring the copy operations and the destructor leaves the class without
// move operations, so [std::move] on it still copies. The copy is still
// reported, and the message names the type and the remedy that is left: adding
// move operations.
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

// a movable type: copying into the member is reported, moving is not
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

// A reference member or a pointee reached through the result of [std::move] is
// an lvalue: it is copied even if its type has move operations. Still reported,
// but the message does not blame the type.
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
// of the [std::move] result itself; the remedy is only stated conditionally.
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

// An assignment through a cast to the base or a qualified call runs the base's
// copy assignment on the derived object, so the message does not name the
// derived type. No assignment gets the new message.
void read_derived(const DerivedRes& res);
void read_copy_only(const CopyOnlyRes& res);

void assigned_through_base_cast_bad(DerivedRes res) {
  DerivedRes copy;
  static_cast<CopyOnlyRes&>(copy) = std::move(res);
  read_derived(copy);
}

void assigned_with_base_operator_bad(DerivedRes res) {
  DerivedRes copy;
  copy.CopyOnlyRes::operator=(std::move(res));
  read_derived(copy);
}

// the same through a cast into a member, with plain copy operations in the base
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

void assigned_from_move_bad(CopyOnlyRes res) {
  CopyOnlyRes copy;
  copy = std::move(res);
  read_copy_only(copy);
}

#if __cplusplus >= 201703L
// Each base of an aggregate is initialised by the base's own constructor, with
// the aggregate as the object. From a moved object of the aggregate's own type,
// the base's copy constructor copies the base part, so the message does not
// name the aggregate.
struct EmptyBase {};

struct AggRes : PlainCopyOnlyRes {
  int extra;
  ~AggRes() {}
};

struct AggRes2 : PlainCopyOnlyRes, EmptyBase {
  ~AggRes2() {}
};

class AggBaseFromSameIntoMember_Bad {
  AggRes res_;

 public:
  explicit AggBaseFromSameIntoMember_Bad(AggRes res)
      : res_{std::move(res), 1} {}
};

class Agg2BaseFromSameIntoMember_Bad {
  AggRes2 res_;

 public:
  explicit Agg2BaseFromSameIntoMember_Bad(AggRes2 res)
      : res_{std::move(res), {}} {}
};

void take_agg2(AggRes2 res);

void agg2_base_from_same_into_callee_bad(AggRes2 res) {
  take_agg2(AggRes2{std::move(res), {}});
}

// from a moved object of the base's own type, the message names the base
class AggBaseFromBaseIntoMember_Bad {
  AggRes res_;

 public:
  explicit AggBaseFromBaseIntoMember_Bad(PlainCopyOnlyRes res)
      : res_{std::move(res), 1} {}
};

// a base with move operations is moved into, nothing is copied
struct AggMovableRes : MovableRes {
  int extra;
};

class AggBaseFromMovableIntoMember_Ok {
  AggMovableRes res_;

 public:
  explicit AggBaseFromMovableIntoMember_Ok(MovableRes res)
      : res_{std::move(res), 1} {}
};
#endif

} // namespace unnecessary_copy_no_move_member
