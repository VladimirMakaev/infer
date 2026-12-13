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

// Declaring the copy operations and the destructor leaves the class without move
// operations, so [std::move] on it still copies. The copy is still reported, and
// the message names the type and the remedy that is left: adding move operations.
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

} // namespace unnecessary_copy_no_move_member
