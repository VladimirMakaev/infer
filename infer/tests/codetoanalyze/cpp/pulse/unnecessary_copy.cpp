/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <assert.h>
#include <list>
#include <map>
#include <memory>
#include <set>
#include <string>
#include <vector>

#include "header.h"

struct Arr {
  int arr[2];
  std::vector<int> vec;
};

Arr& get_a_ref() {
  static Arr a;
  return a;
}

auto global = get_a_ref();

int copy_decl_bad() {
  auto a = get_a_ref(); // unnecessary copy, use a ref
  // call to copy constructor Arr::Arr(a, n$0)
  return a.arr[0];
}

int source_mod_ok() {
  Arr source;
  auto cpy = source;
  source.arr[0] = 9; // source is modified, so copy is not unnecessary as we
                     // can't just add &
  return cpy.arr[0];
}

int source_mod_param_ok(Arr source) {
  auto cpy = source;
  source.arr[0] = 9; // source is modified, so copy is not unnecessary as we
                     // can't just add &
  return cpy.arr[0];
}

void copy_in_branch_bad(bool b) {
  if (b) {
    Arr a;
    auto cpy = a;
  }
}

void copy_in_branch_mod_ok(bool b) {
  if (b) {
    Arr a;
    auto cpy = a;
    cpy.arr[0] = 8;
  }
}

void copy_outside_branch_mod_ok(bool b) {
  Arr a;
  auto cpy = a;
  if (b) {
    cpy.arr[0] = 8;
  }
}

void multiple_copies_bad(bool b) {
  Arr a;
  auto cpy1 = a; // unnecessary copy
  if (b) {
    auto cpy2 = cpy1; // unnecessary copy
  }
}

void modified_copy_decl_ok() {
  auto a = get_a_ref();
  a.arr[0] = 9; // copy modified here, it is not unnecessary
}

// Clang frontend doesn't properly translate array copy constructor
void copy_via_constructor_bad_FN() {
  auto my_arr = Arr{{1, 2}}; // call to constructor
  auto c = my_arr; // copy
  c.arr[0] = 9;
}

int get_first_elem(Arr a) { return a.arr[0]; }

void copy_via_constructor_read_bad() {
  auto my_arr = Arr{{1, 2}}; // call to constructor
  auto cpy_arr = my_arr; // copy
  get_first_elem(cpy_arr);
}

Arr get_a() {
  Arr a;
  return a;
}

void set_to_zero(int arr[]) { arr[0] = 0; }

void modified_interproc_copy_decl_ok() {
  auto a = get_a_ref();
  set_to_zero(a.arr); // copy modified here by callee, it is not unnecessary
}

void copy_vec_bad(std::vector<int> vec) { auto cpy_vec = vec; }

void copy_vec_mod_ok(std::vector<int> vec) {
  auto cpy_vec = vec;
  cpy_vec.push_back(0);
}

class Vec {

 public:
  std::vector<int> vec;
  std::list<Arr> my_list;

  Vec() {
    for (int i = 1; i <= 3; i++) {
      vec.push_back(i);
    }
  }

  Vec(const Vec& v) {
    for (int i = 1; i <= 3; i++)
      vec.push_back(v.get(i));
  }

  void setVec(std::vector<int> my_vec) { vec = std::move(my_vec); }

  void intermediate_field_copy_ok() { setVec(vec); }

  int get(int i) const { return vec[i]; }

  void source_modified_via_unmodeled_ok() {
    auto arr = my_list.front(); // result of unknown call on source is copied
    my_list.pop_front();
    // when checking for modifications, we need to check that arr is propagated
    // from my_list which is modified
  }

  const std::vector<int>& get_const_ref() const { return vec; }
};

void copy_own_vec_bad() {
  Vec vec;
  auto copied_own_vec = vec; // copy
}

void call_get_const_ref_ok(const Vec& v) { auto& x = v.get_const_ref(); }

void call_get_const_ref_bad(const Vec& v) { auto x = v.get_const_ref(); }

// copy created only in one branch
void loop_via_copy_bad(std::vector<std::string>& namesOfTheEntirePopulation) {
  for (const auto name :
       namesOfTheEntirePopulation) { // copies the name unnecessarily
                                     // use const auto&
  }
}

// as opposed to the above one, there is no copy here
void loop_no_copy_ok(std::vector<std::string>& namesOfTheEntirePopulation) {
  for (const auto& name : namesOfTheEntirePopulation) {
  }
}

Arr& get_cond_arr_ref(Arr& arr1, Arr& arr2, bool cond) {
  if (cond) {
    return arr1;
  } else {
    return arr2;
  }
}

void copy_in_both_cases_bad(bool cond) {
  Arr arr1;
  Arr arr2;
  auto cpy = get_cond_arr_ref(arr1, arr2, cond); // call to copy ctor
}

// We can't detect this case because we only keep track of one source
// (arr's abstract value) but in two brances they point to two
// different addresses, making us think that one of them is modified
void copy_in_both_cases_aliasing_bad_FN(bool cond) {
  Arr arr;
  auto cpy = get_cond_arr_ref(arr, arr, cond); // call to copy ctor
}

void copy_in_both_cases_mod_ok(bool cond) {
  Arr arr1;
  Arr arr2;
  auto cpy = get_cond_arr_ref(arr1, arr2, cond); // call to copy ctor
  cpy.arr[0] = 9;
}

void copy_in_both_cases_source_mod_ok(bool cond) {
  Arr arr1;
  Arr arr2;
  auto cpy = get_cond_arr_ref(arr1, arr2, cond); // call to copy ctor
  arr1.arr[0] = 9;
}

void copy_in_both_cases_branch_bad(bool cond) {
  Arr arr1;
  Arr arr2;
  auto cpy = get_cond_arr_ref(arr1, arr2, true); // call to copy ctor
}

void copy_modified_after_abort_ok(std::vector<int> source_vec) {
  auto cpy = source_vec;
  std::vector<int> vec(2);
  int* elt = &vec[1];
  vec.push_back(0);
  int temp = *elt; // abort: vector invalidation, so non-disjunctive
                   // value becomes top
  cpy.push_back(0);
}

namespace ns {

template <typename X>
X creates_copy(X a) {
  return X{a};
}
} // namespace ns

void copy_via_model_bad(Arr arr) {
  auto cpy = ns::creates_copy(arr); // creates copy (via model)
}

void source_modified_before_lib_destructor_ok(std::vector<int>& source_vec) {
  auto cpy = source_vec;
  source_vec[0] = 0;
}

void copy_modified_before_lib_destructor_ok(std::vector<int>& source_vec) {
  auto cpy = source_vec;
  cpy[0] = 0;
}

class String {
 private:
  char* text;
  int size;

 public:
  int x;
  ~String() { delete[] text; } // destructor
  void set_size(int new_size) { size = new_size; }
};

void check_before_custom_destructor_bad(String s) { auto cpy = s; }

void modified_before_custom_destructor_ok(String s) {
  auto cpy = s;
  cpy.set_size(10);
}

int get_size(String s) { return s.x; }
void check_no_move_op_bad(String arg) {
  int x = get_size(std::move(arg)); // String has no auto-generated move
                                    // constructor so there is no move here!
}

void copy_vec_name_contains_copy_ok(std::vector<int> vec) {
  auto copy_vec = vec;
} // variable contains "copy", hence warning should be suppressed

void set_erase_ok(std::set<int> source) {
  auto cpy = source;
  cpy.erase(3); // unmodeled call assumes all non-const ptr args are modified
}

void source_const_fcn_bad(std::set<int> source) {
  auto cpy = source;
  int count =
      source.count(3); // count is a const function which doesn't modify this*
}

void source_dispatch_const_fcn_bad(const std::set<int>& source) {
  auto cpy = source;
  auto it = source.find(3); // const find is dispatched since argument is const
}

void source_dispatch_non_const_fcn_bad(std::set<int> source) {
  auto cpy = source;
  auto it = source.find(3);
}

void iterator_ptr_modified_ok(const std::vector<int>& numbers) {
  auto lDataValues = numbers;
  std::sort(lDataValues.begin(), lDataValues.end());
}

struct SimpleS {
  int a;
  std::vector<int> vec;
};

struct SwapSimple {
  SimpleS v;
  void swap_bad_FN(SwapSimple& x) {
    const auto temp = v;
    v = x.v;
    x.v = temp; // report copy assignment from const
  }
};

struct SwapVector {
  std::vector<int> v;
  void swap_bad_FN(SwapVector& x) {
    const auto temp = v;
    v = x.v;
    x.v = temp; // report copy assignment from const
  }
};

void capture_by_value_ok(SimpleS arg) {
  auto f = [c = arg]() mutable { c.a = 19; };
}

// NOTE: Currently we do not support unnecessary capture-by-value in lambda.
void capture_by_value_bad_FN(SimpleS arg) {
  auto f = [c = arg]() { int n = c.a; };
}

void constructor_bad() {
  std::vector<int> source;
  auto cpy = source;
}

// We can't detect this due to aliasing problem when we analyze the source code
// of shared ptr copy ctor
void shared_ptr_bad_FN(std::shared_ptr<Arr> source) { auto c = source; }

void copy_assignment_bad(std::set<int> source) {
  std::set<int> init_set; // default constructor is called
  init_set = source; // copy assignment operator is called
}

void copy_assignment_ok(std::set<int> source) {
  std::set<int> init_set; // default constructor is called
  init_set = source; // copy assignment operator is called
  source.insert(1); // source modified
}

void move_assignment_ok(std::set<int> source) {
  std::set<int> init_set; // default constructor is called
  init_set =
      std::move(source); // move assignment operator is called, no copy created
}

void get_rvalue_ref(std::set<int>&& x) {}

void copy_and_move_bad(std::set<int> source) {
  std::set<int> c = source;
  get_rvalue_ref(std::move(c)); // We can move source without copy.
}

void copy_and_move_const_ref_ok(const std::set<int>& source) {
  std::set<int> c = source;
  get_rvalue_ref(std::move(c));
}

struct TriviallyCopyable {
  int a;
  float f;
  int* p;
};

void copy_trivially_copyable_ok(TriviallyCopyable source) {
  TriviallyCopyable c = source;
}

class WrapperArr {

  explicit WrapperArr(const Arr& internal_arr) : hidden_arr_(internal_arr) {}

  // unnecessary copy into hidden_arr_, it should be moved
  explicit WrapperArr(Arr&& internal_arr) : hidden_arr_(internal_arr) {}

  const Arr getArr() const { return hidden_arr_; }

 private:
  Arr hidden_arr_;

  void unnecessary_copy_moveable_bad(Arr&& a) {
    hidden_arr_ = a;
    hidden_arr_.arr[0] = 9; // it is ok that the copy is modified since it has
                            // the ownership of the object.
  }

  void unnecessary_copy_moveable_source_mod_ok(Arr&& a) {
    hidden_arr_ = a;
    a.arr[0] = 9; // we cannot suggest move above as source is modified
  }

  void unnecessary_copy_moveable_copy_mod_bad(Arr&& a) {
    hidden_arr_ = a;
    hidden_arr_.arr[0] = 9; // copy can be modified since it will have the
                            // ownership of the object.
  }

  void copy_assignment_from_this_ok() {
    Arr local_arr; // default constructor is called
    local_arr = hidden_arr_; // copy assignment operator is called but it is
                             // from a member field which cannot be moved.
  }
};

namespace my_proj {
struct CheapToCopy {
  std::vector<int> vec;
};

void cheap_to_copy_ok(CheapToCopy source) { auto c = source; }
}; // namespace my_proj

void unnecessary_copy_initializer_list(std::vector<int> c1,
                                       std::vector<int> c2) {
  for (const auto& c : {c1, c2}) {
  }
  // fix here is not to add & but use ptrs
  // for (const auto* c : { &c1, &c2 }) // use *c
}

class LockedPtr {};

class MyValueOr {
  bool b;
  Arr& value;
  std::shared_ptr<Arr> shared_ptr;
  LockedPtr lock();
  LockedPtr rlock();

 public:
  MyValueOr();

  Arr value_or(const Arr& default_value) const {
    if (b) {
      return value;
    } else {
      return default_value;
    }
  }

  Arr get_arr_implicit_cpy() const { return get_a_ref(); }

  std::shared_ptr<Arr> cpy_shared_ptr() const { return shared_ptr; }

  Arr intentional_copy() const { return get_a_ref(); }

  Arr intentional_cpy_under_lock() {
    auto l = lock();
    return value;
  }

  Arr intentional_cpy_under_rlock_ok() {
    auto l = rlock();
    auto result = value;
    return result;
  }

  Arr no_cpy_NRVO() const {
    Arr x;
    return x;
  }

  void suppress_intentional_cpy_under_lock(Arr src) {
    auto l = lock();
    auto tgt = src;
  }
};

void call_value_or_bad(const MyValueOr& c) {
  const static Arr f{};
  Arr g = c.value_or(f);
}

void call_value_or_ok(const MyValueOr& c) {
  const static Arr f{};
  Arr g = c.value_or(f);
  g.arr[0] = 42;
}

void call_get_arr_implicit_cpy_bad(const MyValueOr& c) {
  Arr g = c.get_arr_implicit_cpy();
}

void call_cpy_shared_ptr_ok(const MyValueOr& c) { auto g = c.cpy_shared_ptr(); }

void call_intentional_copy_ok(const MyValueOr& c) {
  auto g = c.intentional_copy();
}

void call_intentional_cpy_under_lock_ok(MyValueOr c) {
  auto g = c.intentional_cpy_under_lock();
}

void call_no_cpy_NRVO_ok(const MyValueOr& c) { auto g = c.no_cpy_NRVO(); }

class ClassWithoutConstructDef {
  int __internal_field;
  std::vector<int> __internal_vec;

  // we should detect copy assignment and suggest a move into the field
  void field_setter_bad(std::vector<int> vec) {
    __internal_vec = vec; // copy assignment
  }

 public:
  ClassWithoutConstructDef(const ClassWithoutConstructDef& src);
  int* get_field_ref() { return &__internal_field; }
};
void assign_value_unknown(int* ref, int v);

void modify_by_unknown_ok(const ClassWithoutConstructDef& src) {
  ClassWithoutConstructDef tgt = src;
  assign_value_unknown(tgt.get_field_ref(), 42);
}

void call_unknown_constructor_twice_ok(const ClassWithoutConstructDef& src) {
  ClassWithoutConstructDef tgt = src;
  assign_value_unknown(tgt.get_field_ref(), 42);
  ClassWithoutConstructDef dummy = tgt;
  assign_value_unknown(dummy.get_field_ref(), 42);
}

#define LOCAL_MACRO(accessor) \
  {                           \
    auto cpy = (accessor);    \
  }

void foo(std::vector<int> my_vec) { LOCAL_MACRO(my_vec); }

class CopiedToField1_Bad {
  Arr field;

 public:
  CopiedToField1_Bad(Arr a) : field(a) {}
};

class CopiedToField1_Ok {
  Arr field;

 public:
  CopiedToField1_Ok(Arr a) : field(std::move(a)) {}
};

class CopiedToField2_Bad {
  Arr field;

 public:
  CopiedToField2_Bad(Arr a) { field = a; }
};

class CopiedToField2_Ok {
  Arr field;

 public:
  CopiedToField2_Ok(Arr a) { field = std::move(a); }
};

// the user-declared destructor prevents implicit move operations
struct NoMoveOps {
  ~NoMoveOps();
  std::vector<int> vec;
};

// reported without a `std::move` autofix, which would still copy
class CopiedToFieldNoMoveOps_Bad {
  NoMoveOps field;

 public:
  CopiedToFieldNoMoveOps_Bad(NoMoveOps a) { field = a; }

  void set_from_local_bad() {
    NoMoveOps local;
    local.vec.push_back(42);
    field = local;
  }
};

struct DeclaredMoveOps {
  ~DeclaredMoveOps();
  DeclaredMoveOps() = default;
  DeclaredMoveOps(const DeclaredMoveOps&) = default;
  DeclaredMoveOps(DeclaredMoveOps&&) = default;
  DeclaredMoveOps& operator=(const DeclaredMoveOps&) = default;
  DeclaredMoveOps& operator=(DeclaredMoveOps&&) = default;
  std::vector<int> vec;
};

class CopiedToFieldDeclaredMoveOps_Bad {
  DeclaredMoveOps field;

 public:
  CopiedToFieldDeclaredMoveOps_Bad(DeclaredMoveOps a) { field = a; }
};

// Moving a value that owns nothing outside itself copies it, so a copy of one
// has no cheaper alternative and is not reported. Whether the class declares
// move operations makes no difference, and adding them would not help either.
struct PointerFreeInner {
  float x;
  float y;
};

struct PointerFreeNoMoveOps {
  float a;
  float matrix[16];
  int counts[4];
  PointerFreeInner inner;
  ~PointerFreeNoMoveOps();
};

class CopiedToFieldPointerFreeNoMoveOps_Ok {
  PointerFreeNoMoveOps field;

 public:
  CopiedToFieldPointerFreeNoMoveOps_Ok(PointerFreeNoMoveOps a) { field = a; }
};

// the same shape, but owning the heap: still reported, and still told to add
// move operations
struct OwningNoMoveOps {
  float a;
  std::vector<int> vec;
  std::string str;
  std::shared_ptr<int> shared;
  int* raw;
  ~OwningNoMoveOps();
};

class CopiedToFieldOwningNoMoveOps_Bad {
  OwningNoMoveOps field;

 public:
  CopiedToFieldOwningNoMoveOps_Bad(OwningNoMoveOps a) { field = a; }
};

// pointer-free and movable: moving it still copies it, so this is not reported
// either
struct PointerFreeWithMoveOps {
  float matrix[16];
  float scale;
  PointerFreeWithMoveOps() = default;
  PointerFreeWithMoveOps(const PointerFreeWithMoveOps& other);
  PointerFreeWithMoveOps& operator=(const PointerFreeWithMoveOps& other) =
      default;
  PointerFreeWithMoveOps(PointerFreeWithMoveOps&&) = default;
  PointerFreeWithMoveOps& operator=(PointerFreeWithMoveOps&&) = default;
};

class CopiedToFieldPointerFreeWithMoveOps_Ok {
  PointerFreeWithMoveOps field;

 public:
  CopiedToFieldPointerFreeWithMoveOps_Ok(PointerFreeWithMoveOps a) {
    field = a;
  }
};

// A class can declare both move operations and still copy in them, so that both
// objects keep the payload. The declarations say nothing; only the bodies do.
struct MoveOpsThatCopy {
  std::string str;
  std::vector<int> vec;
  MoveOpsThatCopy() = default;
  MoveOpsThatCopy(const MoveOpsThatCopy&) = default;
  MoveOpsThatCopy& operator=(const MoveOpsThatCopy&) = default;
  MoveOpsThatCopy(MoveOpsThatCopy&& o) : str(o.str), vec(o.vec) {}
  MoveOpsThatCopy& operator=(MoveOpsThatCopy&& o) {
    str = o.str;
    vec = o.vec;
    return *this;
  }
};

class CopiedToFieldMoveOpsThatCopy_Bad {
  MoveOpsThatCopy field;

 public:
  // reported without a `std::move` autofix: the move assignment copies, so
  // moving saves nothing
  CopiedToFieldMoveOpsThatCopy_Bad(MoveOpsThatCopy a) { field = a; }
};

// the same, with the copying move operations defined out of line
struct OutOfLineMoveOpsThatCopy {
  std::string str;
  OutOfLineMoveOpsThatCopy() = default;
  OutOfLineMoveOpsThatCopy(const OutOfLineMoveOpsThatCopy&) = default;
  OutOfLineMoveOpsThatCopy& operator=(const OutOfLineMoveOpsThatCopy&) =
      default;
  OutOfLineMoveOpsThatCopy(OutOfLineMoveOpsThatCopy&& o);
  OutOfLineMoveOpsThatCopy& operator=(OutOfLineMoveOpsThatCopy&& o);
};

OutOfLineMoveOpsThatCopy::OutOfLineMoveOpsThatCopy(OutOfLineMoveOpsThatCopy&& o)
    : str(o.str) {}

OutOfLineMoveOpsThatCopy& OutOfLineMoveOpsThatCopy::operator=(
    OutOfLineMoveOpsThatCopy&& o) {
  str = o.str;
  return *this;
}

class CopiedToFieldOutOfLineMoveOpsThatCopy_Bad {
  OutOfLineMoveOpsThatCopy field;

 public:
  CopiedToFieldOutOfLineMoveOpsThatCopy_Bad(OutOfLineMoveOpsThatCopy a) {
    field = a;
  }
};

// a reference avoids a copy whatever the type holds, so the remedy here is
// still a reference
class HoldsPointerFree {
  PointerFreeWithMoveOps pod;

 public:
  const PointerFreeWithMoveOps& get_const_ref() const { return pod; }
};

void copy_pointer_free_const_refable_bad(const HoldsPointerFree& h) {
  auto x = h.get_const_ref();
}

// a data member inherited from a base counts: the frontend puts it in the
// derived class's fields
struct BaseThatOwns {
  std::vector<int> vec;
};

struct DerivedOfOwning : BaseThatOwns {
  float matrix[4];
  ~DerivedOfOwning();
};

class CopiedToFieldDerivedOfOwning_Bad {
  DerivedOfOwning field;

 public:
  CopiedToFieldDerivedOfOwning_Bad(DerivedOfOwning a) { field = a; }
};

struct PointerFreeBase {
  float base_matrix[8];
};

struct DerivedPointerFree : PointerFreeBase {
  float matrix[4];
  ~DerivedPointerFree();
};

class CopiedToFieldDerivedPointerFree_Ok {
  DerivedPointerFree field;

 public:
  CopiedToFieldDerivedPointerFree_Ok(DerivedPointerFree a) { field = a; }
};

// One arm of a conditional copy-constructs from a local, so the suggestion is
// to move from that arm. That is a move remedy, so a pointer-free type is out
// of scope here too.
void use_pointer_free(const PointerFreeWithMoveOps&);

void copy_pointer_free_from_conditional_arm_ok(bool c) {
  PointerFreeWithMoveOps local;
  PointerFreeWithMoveOps x = c ? local : PointerFreeWithMoveOps();
  use_pointer_free(x);
}

struct OwningWithMoveOps {
  std::vector<int> vec;
  OwningWithMoveOps() = default;
  OwningWithMoveOps(const OwningWithMoveOps& other);
  OwningWithMoveOps& operator=(const OwningWithMoveOps& other) = default;
  OwningWithMoveOps(OwningWithMoveOps&&) = default;
  OwningWithMoveOps& operator=(OwningWithMoveOps&&) = default;
};

void use_owning(const OwningWithMoveOps&);

void copy_owning_from_conditional_arm_bad(bool c) {
  OwningWithMoveOps local;
  OwningWithMoveOps x = c ? local : OwningWithMoveOps();
  use_owning(x);
}

// A copy that `folly::get_default` returned is answered with
// `folly::get_ref_default` or `folly::get_ptr`, a reference, so it stays
// reported however cheap the type is.
namespace folly {
template <typename M, typename K, typename V>
V get_default(const M& map, const K& key, const V& dflt) {
  auto found = map.find(key);
  return found == map.end() ? dflt : found->second;
}
} // namespace folly

void copy_pointer_free_from_get_default_bad(
    const std::map<int, PointerFreeWithMoveOps>& map,
    const PointerFreeWithMoveOps& dflt) {
  auto x = folly::get_default(map, 1, dflt);
  use_pointer_free(x);
}

// control: a hand-written move operation that really moves must keep its
// autofix
struct HandWrittenRealMoveOps {
  int* p;
  HandWrittenRealMoveOps() : p(nullptr) {}
  ~HandWrittenRealMoveOps() { delete p; }
  HandWrittenRealMoveOps(const HandWrittenRealMoveOps& o)
      : p(o.p ? new int(*o.p) : nullptr) {}
  HandWrittenRealMoveOps& operator=(const HandWrittenRealMoveOps& o) {
    delete p;
    p = o.p ? new int(*o.p) : nullptr;
    return *this;
  }
  HandWrittenRealMoveOps(HandWrittenRealMoveOps&& o) : p(o.p) { o.p = nullptr; }
  HandWrittenRealMoveOps& operator=(HandWrittenRealMoveOps&& o) {
    delete p;
    p = o.p;
    o.p = nullptr;
    return *this;
  }
};

class CopiedToFieldHandWrittenRealMoveOps_Bad {
  HandWrittenRealMoveOps field;

 public:
  CopiedToFieldHandWrittenRealMoveOps_Bad(HandWrittenRealMoveOps a) {
    field = a;
  }
};

// control: move operations declared in the class and defaulted out of line
// really move
struct OutOfLineDefaultedMoveOps {
  std::string str;
  OutOfLineDefaultedMoveOps() = default;
  OutOfLineDefaultedMoveOps(const OutOfLineDefaultedMoveOps&) = default;
  OutOfLineDefaultedMoveOps& operator=(const OutOfLineDefaultedMoveOps&) =
      default;
  OutOfLineDefaultedMoveOps(OutOfLineDefaultedMoveOps&& o);
  OutOfLineDefaultedMoveOps& operator=(OutOfLineDefaultedMoveOps&& o);
};

OutOfLineDefaultedMoveOps::OutOfLineDefaultedMoveOps(
    OutOfLineDefaultedMoveOps&& o) = default;

OutOfLineDefaultedMoveOps& OutOfLineDefaultedMoveOps::operator=(
    OutOfLineDefaultedMoveOps&& o) = default;

class CopiedToFieldOutOfLineDefaultedMoveOps_Bad {
  OutOfLineDefaultedMoveOps field;

 public:
  CopiedToFieldOutOfLineDefaultedMoveOps_Bad(OutOfLineDefaultedMoveOps a) {
    field = a;
  }
};

// A class can move in one of its move operations and copy in the other, so
// which one the copy site reaches decides whether `std::move` there pays.
struct MoveCtorMovesAssignmentCopies {
  std::string str;
  std::vector<int> vec;
  MoveCtorMovesAssignmentCopies() = default;
  MoveCtorMovesAssignmentCopies(const MoveCtorMovesAssignmentCopies&) = default;
  MoveCtorMovesAssignmentCopies& operator=(
      const MoveCtorMovesAssignmentCopies&) = default;
  MoveCtorMovesAssignmentCopies(MoveCtorMovesAssignmentCopies&& o)
      : str(std::move(o.str)), vec(std::move(o.vec)) {}
  MoveCtorMovesAssignmentCopies& operator=(MoveCtorMovesAssignmentCopies&& o) {
    str = o.str;
    vec = o.vec;
    return *this;
  }
};

class ConstructedIntoFieldMoveCtorMoves_Bad {
  MoveCtorMovesAssignmentCopies field;

 public:
  // keeps its autofix: `field(a)` becomes a move construction, and the move
  // constructor is the operation that really moves
  ConstructedIntoFieldMoveCtorMoves_Bad(MoveCtorMovesAssignmentCopies a)
      : field(a) {}
};

struct MoveCtorCopiesAssignmentMoves {
  std::string str;
  std::vector<int> vec;
  MoveCtorCopiesAssignmentMoves() = default;
  MoveCtorCopiesAssignmentMoves(const MoveCtorCopiesAssignmentMoves&) = default;
  MoveCtorCopiesAssignmentMoves& operator=(
      const MoveCtorCopiesAssignmentMoves&) = default;
  MoveCtorCopiesAssignmentMoves(MoveCtorCopiesAssignmentMoves&& o)
      : str(o.str), vec(o.vec) {}
  MoveCtorCopiesAssignmentMoves& operator=(MoveCtorCopiesAssignmentMoves&& o) {
    str = std::move(o.str);
    vec = std::move(o.vec);
    return *this;
  }
};

class CopiedToFieldMoveAssignmentMoves_Bad {
  MoveCtorCopiesAssignmentMoves field;

 public:
  // keeps its autofix: `field = a` becomes a move assignment, and the move
  // assignment is the operation that really moves
  CopiedToFieldMoveAssignmentMoves_Bad(MoveCtorCopiesAssignmentMoves a) {
    field = a;
  }
};

struct Arrs {
  Arr a;
  Arr b;
};

class CopiedToField3_Last_Bad {
  Arrs field1;
  Arr field2;

 public:
  // last copy could be avoided
  CopiedToField3_Last_Bad(Arrs as) {
    field1 = as;
    field2 = as.a;
  }
};

class PassedToUnknown_Bad {
  Arr field;

  static void unknown(Arr a);

 public:
  PassedToUnknown_Bad(Arr a) { unknown(a); }
};

class PassedToUnknown_Ok {
  Arr field;

  static void unknown(Arr a);

 public:
  PassedToUnknown_Ok(Arr a) { unknown(std::move(a)); }
};

class PassedToUnknownRef_Bad {
  Arr field;

  static void unknown(const Arr& a);

 public:
  // Ideally, the parameter can be changed to const-ref, but this pattern is not
  // common in practice. The test is just for showing checker's behavior.
  PassedToUnknownRef_Bad(Arr a) { unknown(a); }
};

class CopiedToMultipleField_Last_Bad {
  Arr field1;
  Arr field2;

 public:
  // Ideally, the last copy can be avoided by std::move, but this pattern is not
  // common in practice. The test is just for showing checker's behavior.
  CopiedToMultipleField_Last_Bad(Arr a) : field1(a), field2(a) {}
};

void global_setter_ok(const Arr& arr) {
  global = arr; // don't suggest std::move(arr) due to const
}

void modify_arg(std::vector<int> arg) { arg.push_back(42); }

void intermediate_copy_modified_unused_bad(std::vector<int> input) {
  modify_arg(input); // copy from input to an intermediate which is modified
  // input is never used so it is ok to suggest move
}

int intermediate_copy_modified_used_ok(std::vector<int> input) {
  modify_arg(input); // copy from input to an intermediate which is modified
  return input.size(); // input is used, we can't trivially suggest move without
                       // also moving its uses to before the copy is made which
                       // might hurt performance if accesses are conditional.
                       // Better don't report.
}

void intermediate_copy_modified_local_unused_bad() {
  std::vector<int> input = {0};
  input.push_back(1);
  modify_arg(input); // copy from input to an intermediate which is modified
  // input is never used so it is ok to suggest move
}

int intermediate_copy_modified_local_used_ok() {
  std::vector<int> input = {0};
  modify_arg(input); // copy from input to an intermediate which is modified
  return input[0];
}

int intermediate_local_copy_used_ok() {
  Arr input;
  int x = get_first_elem(input); // copy from input to an intermediate
  input.arr[0] = 0; // can't suggest moving input as it is used
  return x;
}

void copy_assignment_const_ref_member_ok(const Arr& arr) {
  std::vector<int> my_vec;
  my_vec = arr.vec;
}

void copy_assignment_const_value_param_bad(const Arr arr) {
  Arr my_arr;
  my_arr = arr; // fix here is to remove const from param type
}

void copy_assignment_const_ref_param_ok(const Arr& arr) {
  Arr my_arr;
  const Arr& c = arr;
  my_arr = c;
}

int intermediate_copy_assignment_const_ref_ok(const Arr& arr) {
  const auto& c = arr;
  return get_first_elem(c);
}

int intermediate_copy_assignment_const_value_bad(const Arr arr) {
  return get_first_elem(arr); // fix here is to remove const from param type
}

struct Wrapper {
  Arr my_field;
  const Arr& get_const_ref();

  void intermediate_const_ref_callee_ok() { get_first_elem(get_const_ref()); }

  void assignment_const_ref_ok() { my_field = get_const_ref(); }
};
class FVector {

  FVector(FVector const& rhs) {
    table_ = rhs.table_; // don't report on copy ctors
  }

  FVector& operator=(FVector const& rhs) {
    if (this != &rhs) {
      table_ = rhs.table_; // don't report on copy ctors
    }
    return *this;
  }

 protected:
  std::vector<int> table_;
};

void call_templated_func_specialized_int(const std::vector<int>& arg) {
  copy_in_header_bad(arg);
}

void call_templated_func_specialized_string(
    const std::vector<std::string>& arg) {
  copy_in_header_bad(arg);
}

class NonTrivialCopyClass {

 public:
  NonTrivialCopyClass& operator=(const NonTrivialCopyClass& rhs) {
    if (this == &rhs) {
      return *this;
    }
    return *this;
  }

 private:
  long my_int1_;
  long my_int2_;
};

class NonTrivialCopySmallClass {
 public:
  NonTrivialCopySmallClass& operator=(const NonTrivialCopySmallClass& rhs) {
    if (this == &rhs) {
      return *this;
    }
    return *this;
  }

 private:
  int my_int1_;
};

class FieldCopyClass {

 public:
  Arr my_arr1_;
  Arr my_arr2_;
  NonTrivialCopyClass nt_;
  NonTrivialCopySmallClass nt_small_;

  void set_field_ok(Arr arg) {
    my_arr1_ = my_arr2_; // rhs is a field, we cannot suggest move
  }

  // pointer-free, so moving it would copy it just the same
  void copy_assign_pointer_free_ok(NonTrivialCopyClass arg) { nt_ = arg; }

  void copy_assign_small_ok(NonTrivialCopySmallClass arg) { nt_small_ = arg; }

  void copy_assign_from_global_ok() {
    my_arr1_ = global; // rhs is a global, we cannot suggest move
  }

  FieldCopyClass* getPtr() { return this; }
  void copy_assign_from_this_pointed_ok() {
    auto t = getPtr();
    my_arr1_ = t->my_arr1_;
  }
};

void intermediate_copy_global_ok() {
  get_first_elem(global); // we cannot suggest moving global
}

class CopyConstructGlobalOk {
  Arr my_arr;

 public:
  CopyConstructGlobalOk() : my_arr(global) {}
};

void copy_from_global_bad(bool b) { auto x = b ? global : global; }

class CopyConstructFromRefOk {
  Arr my_arr;

 public:
  CopyConstructFromRefOk(Arr& arr) : my_arr(arr) {}
};

class CopyConstructFromRefBad1 {
  Arr my_arr;

 public:
  CopyConstructFromRefBad1(Arr arr) : my_arr(arr) {}
};

class CopyConstructFromRefBad2 {
  Arr my_arr;

 public:
  CopyConstructFromRefBad2(Arr&& arr) : my_arr(arr) {}
};

std::map<std::string, std::string> unreliable_source_ok(
    const std::map<std::string, std::string>& input) {
  auto modified = input; // the source of `modified` was `input` in the copy map
  for (const auto& elem : input) {
    modified[elem.first] = "abc";
  }
  return modified;
  // the source of `modified` was `__range` from the for loop iteration, thus it
  // did not correctly check `modified` is modified.
}

void copy_assignment_from_lvalue_ref_ok_intermediate_bad(std::string& str,
                                                         Arr arr) {
  std::string s;
  s = str; // no report here since we can't safely move str without affecting
           // callees
  int res = get_first_elem(arr); // we still wanna report here
}

void normal_copy_from_lvalue_ref_bad(std::string& str) {
  auto f = str; // still report here
}

void intermediate_copy_from_lvalue_ref_ok(Arr& arr) {
  get_first_elem(arr); // don't report since we can't safely move str without
                       // affecting callees
}

void intermediate_copy_from_pointer_ok(Arr* arr) { get_first_elem(*arr); }

std::string unknown_modification_twice_ok(std::string p) {
  std::string path = p;
  std::replace(path.begin(), path.end(), '\\', '/');
  return path;
}

void assert_false(
    const std::string& s) { // summary for this results in 0 disjuncts
  assert(false);
};

struct NonDisjJoin_ok {

  NonDisjJoin_ok(std::string myStr, int k) : NonDisjJoin_ok(myStr) {
    if (k > 0) {
      assert_false(myStr);
    } // here we were joining 0 disjuncts (with NonDisj.bottom) with Foo(myStr)
    // which resulted in ignoring the read of myStr in the conditional. Fixed
    // now.
  }

  NonDisjJoin_ok(std::string s) {}
};

struct NonDisjJoinLoop_ok_FP {

  NonDisjJoinLoop_ok_FP(std::string myStr, int k)
      : NonDisjJoinLoop_ok_FP(myStr) {
    for (int i = 0; i < k; i++) {
      assert_false(myStr);
    } // still doesn't work. TODO
  }

  NonDisjJoinLoop_ok_FP(std::string s) {}
};

struct Ptr {
  int* ptr;
  std::vector<int> vec;
};

Ptr* get_unknown_ptr_field();

Ptr global_ptr;
class UnownedTest {
  Arr field;
  Ptr ptr_field;
  std::vector<int> vec_field;
  int* ptr;

  void copy_assignment_points_to_global_ok() {
    auto& ref = global;
    field = ref; // we can't suggest moving here
  }

  void copy_assignment_copy_of_global_bad() {
    auto ref = global;
    field = ref; // moving is ok here
  }

  Arr* get_global_ptr() { return &global; }

  void copy_assignment_via_callee_points_to_global_ok() {
    auto& ref = get_global_ptr()->vec;
    vec_field = ref; // we can't suggest moving here
  }

  void copy_assignment_points_to_ref_param_ok(Arr& param) {
    auto& ref = param;
    field = ref; // we can't suggest moving here
  }

  void intermediate_copy_points_to_global_ok() {
    auto& ref = global;
    get_first_elem(ref);
  }

  void intermediate_copy_copy_of_global_bad() {
    auto ref = global;
    get_first_elem(ref); // ok to move here
  }

  void intermediate_copy_via_callee_points_to_global_ok() {
    auto& ref = get_global_ptr()->vec;
    modify_arg(ref); // we can't suggest moving here
  }

  void intermediate_copy_points_to_ref_param_ok(Arr& param) {
    auto& ref = param;
    get_first_elem(ref);
  }

  void copy_assignment_copy_ptr_bad() {
    Ptr c{};
    c.ptr = global_ptr.ptr;
    ptr_field = c; // ok to move here
  }

  void copy_assign_from_unknown_ok() { ptr_field = *get_unknown_ptr_field(); }
};

struct ArrWrap {
  Arr arr;
};

void captured_by_ref_ok() {
  Arr x;
  auto _ = [&]() {
    ArrWrap y;
    y.arr = x;
    return y;
  };
  x.arr[0] = 42;
}

// the same capture, copied into the field by the constructor instead of by
// assignment: the lambda still cannot know how often it is called
void captured_by_ref_constructed_into_field_ok() {
  Arr x;
  auto make = [&]() { return ArrWrap{x}; };
  make();
  make();
}

// the by-value capture of a mutable lambda belongs to the lambda, so moving out
// of it is what the run-once continuation idiom wants
void captured_by_value_constructed_into_field_bad() {
  Arr x;
  auto make = [x]() mutable { return ArrWrap{x}; };
  make();
}

class UnownedArrayTest {
  Arr field;

  int copy_assignment_points_to_global_same_index_ok() {
    auto& ref = global;
    int x = ref.arr[0] + global.arr[0];
    field = ref; // we can't suggest moving here
    return x;
  }

  int copy_assignment_copy_of_global_same_index_bad() {
    auto ref = global;
    int x = ref.arr[0] + global.arr[0];
    field = ref; // moving is ok here
    return x;
  }
};

// arrays captured by value are copied element by element only if their
// elements have no destructor
struct ArrCopyCtor {
  int arr[2];
  ArrCopyCtor() {}
  ArrCopyCtor(const ArrCopyCtor& other) : arr{other.arr[0], other.arr[1]} {}
};

void capture_array_by_value_ok() {
  ArrCopyCtor a[2];
  auto f = [a]() mutable { a[0].arr[0] = 19; };
}

int capture_array_by_value_source_modified_ok() {
  ArrCopyCtor a[2];
  auto f = [a]() { return a[0].arr[0]; };
  a[0].arr[0] = 42;
  return f();
}

// NOTE: Currently we do not support unnecessary capture-by-value in lambda.
void capture_array_by_value_bad_FN() {
  ArrCopyCtor a[2];
  auto f = [a]() { int n = a[0].arr[0]; };
}

void use_string(const std::string& s);

// the arms of `?:` have different types, so its result is a temporary that one
// arm copy-constructs: a reference would not avoid the copy
void copy_from_mixed_conditional_ok(const std::string& p) {
  std::string m = p.empty() ? "x" : p;
  use_string(m);
}

void copy_from_lvalue_conditional_bad(bool c,
                                      const std::string& a,
                                      const std::string& b) {
  std::string m = c ? a : b;
  use_string(m);
}

// `c ? std::move(local) : "x"` would avoid the copy
void copy_from_local_in_mixed_conditional_bad(bool c) {
  std::string local = "abc";
  std::string m = c ? local : "x";
  use_string(m);
}

struct LookupState {
  bool found;
  std::string s;
};

void fill_state(LookupState* state);

// reported in C++11, where the result of `?:` is a temporary copied from
// `state.s`, which `std::move(state.s)` would avoid
std::string return_local_field_in_mixed_conditional_bad() {
  LookupState state;
  fill_state(&state);
  return state.found ? state.s : std::string("not found");
}

struct NoMoveCtor {
  NoMoveCtor();
  NoMoveCtor(const NoMoveCtor& other);
  ~NoMoveCtor();
  std::vector<int> v;
};

NoMoveCtor make_no_move_ctor();
void fill_no_move_ctor(NoMoveCtor* x);

// moving would still copy
NoMoveCtor return_local_without_move_ctor_in_mixed_conditional_ok(bool c) {
  NoMoveCtor local;
  fill_no_move_ctor(&local);
  return c ? local : make_no_move_ctor();
}

namespace std {
// like the algorithms of the library, reaches the elements through the raw
// pointers of the iterators
template <class It>
void zero_range_for_test(It first, It last) {
  for (auto p = first.base(); p != last.base(); ++p) {
    *p = 0;
  }
}
} // namespace std

int copy_modified_by_std_function_through_iterators_ok(
    const std::vector<int>& v) {
  std::vector<int> c = v;
  std::zero_range_for_test(c.begin(), c.end());
  return c[0];
}

struct Lists {
  std::vector<std::vector<int>> lists;

  void clear_list(int i) { lists[i].clear(); }

  int source_modified_by_callee_ok(int i) {
    const std::vector<int> c = lists[i];
    clear_list(i);
    int s = 0;
    for (int x : c) {
      s += x;
    }
    return s;
  }

  int source_not_modified_bad(int i) {
    const std::vector<int> c = lists[i];
    int s = 0;
    for (int x : c) {
      s += x;
    }
    return s;
  }
};

void take_two_ptrs(std::shared_ptr<int> a, std::shared_ptr<int> b);
void use_ptr(const std::shared_ptr<int>& p);

// the order of evaluation of the arguments is unspecified: `v` cannot be moved
// into either of them
void same_variable_passed_twice_ok(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  take_two_ptrs(v, v);
}

std::shared_ptr<int> identity_ptr(const std::shared_ptr<int>& p);

// the use of `v` by the other argument is in a nested call
void same_variable_in_nested_call_of_other_argument_ok(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  take_two_ptrs(identity_ptr(v), v);
}

// the same, with the nested read second: argument order is unspecified, so
// neither order may be moved from and the two must be treated alike
void same_variable_in_nested_call_of_other_argument_reversed_ok(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  take_two_ptrs(v, identity_ptr(v));
}

void take_two_ptrs_outer(std::shared_ptr<int> a, std::shared_ptr<int> b);
std::shared_ptr<int> wrap_ptr(std::shared_ptr<int> p);

// the copy and the read are not arguments of the same call: each is nested in
// its own sibling call, and they only meet at the outer one. This is the shape
// real code takes, and the reason the check follows the whole expression rather
// than one call's actuals.
void same_variable_in_two_sibling_inner_calls_ok(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  take_two_ptrs_outer(identity_ptr(v), wrap_ptr(v));
}

struct TakesTwoPtrs {
  std::shared_ptr<int> first;
  std::shared_ptr<int> second;
  TakesTwoPtrs(std::shared_ptr<int> a, std::shared_ptr<int> b);
};

// a braced-init-list evaluates its clauses left to right, so `identity_ptr(v)`
// runs before `v` is copied and moving `v` into the second clause is safe: the
// advice is correct and the copy is reported
void same_variable_in_nested_call_of_braced_constructor_bad(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  TakesTwoPtrs t{identity_ptr(v), v};
  use_ptr(t.second);
}

// the parenthesized twin, whose argument order IS unspecified, so `v` must not
// be moved and this report is a false positive. Nothing reaching the report
// site distinguishes the two: the frontend gives them identical instructions
// and the AST exporter does not say whether a constructor call came from
// braces, so a copy feeding a constructor is conservatively still reported
void FP_same_variable_in_nested_call_of_constructor_ok(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  TakesTwoPtrs t(identity_ptr(v), v);
  use_ptr(t.second);
}

std::shared_ptr<int> wrap_read_ptr(std::shared_ptr<int> p);
std::shared_ptr<int> wrap_copy_ptr(std::shared_ptr<int> p);
void take_two_ptrs_fn(std::shared_ptr<int> a, std::shared_ptr<int> b);

// the copy and the read are not arguments of the constructor itself: each is
// one call deeper, and the two clauses meet only at the braced constructor. Its
// clauses are still sequenced left to right, so the advice is still correct and
// the copy is still reported
void same_variable_deeper_in_braced_constructor_bad(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  TakesTwoPtrs t{wrap_read_ptr(identity_ptr(v)), wrap_copy_ptr(v)};
  use_ptr(t.second);
}

// the same depth, but the two meet at an ordinary call, whose argument order is
// unspecified: `v` may be read after the move, so no advice is given
void same_variable_deeper_in_call_arguments_ok(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  take_two_ptrs_fn(wrap_read_ptr(identity_ptr(v)), wrap_copy_ptr(v));
}

// A by-value PARAMETER reaches a call differently from a local: the frontend
// loads it into an identifier first and passes that, where a local is passed by
// address. The sibling is the same sibling either way, so these must behave
// like the local cases above.
void same_variable_in_nested_call_of_other_argument_param_ok(
    std::shared_ptr<int> v) {
  take_two_ptrs(identity_ptr(v), v);
}

void same_variable_in_nested_call_of_other_argument_param_reversed_ok(
    std::shared_ptr<int> v) {
  take_two_ptrs(v, identity_ptr(v));
}

void same_variable_in_two_sibling_inner_calls_param_ok(std::shared_ptr<int> v) {
  take_two_ptrs_outer(identity_ptr(v), wrap_ptr(v));
}

void take_one_ptr(std::shared_ptr<int> a);

void variable_passed_once_bad(int x) {
  std::shared_ptr<int> v = std::make_shared<int>(x);
  take_one_ptr(v);
}

// the control for the parameter cases: nothing else reads it, so the advice
// stands
void variable_passed_once_param_bad(std::shared_ptr<int> v) { take_one_ptr(v); }

// a parameter whose copy and whose reader meet at a CONSTRUCTOR is still
// reported, exactly as the local version is: braced and parenthesized
// constructor calls cannot be told apart here
void FP_same_variable_in_nested_call_of_constructor_param_ok(
    std::shared_ptr<int> v) {
  TakesTwoPtrs t(identity_ptr(v), v);
  (void)t;
}

struct InfoWithId {
  std::string id;
};

InfoWithId* get_info_with_id();

// the object behind `g` is not owned by the procedure: moving from it could
// break its owner
void copy_assign_from_unowned_pointee_ok(InfoWithId& out) {
  InfoWithId* g = get_info_with_id();
  if (g != nullptr) {
    out.id = g->id;
  }
}

void copy_assign_from_pointee_of_local_bad(InfoWithId& out) {
  InfoWithId local;
  local.id = "a";
  InfoWithId* p = &local;
  out.id = p->id;
}

// `local` is `const`: neither a reference nor `std::move` avoids the copy
void copy_from_const_local_in_mixed_conditional_ok(bool c) {
  const std::string local = "abc";
  std::string m = c ? local : "x";
  use_string(m);
}

void copy_from_ref_to_const_in_mixed_conditional_ok(bool c) {
  std::string local = "abc";
  const std::string& r = local;
  std::string m = c ? r : "x";
  use_string(m);
}

struct WithName {
  std::string name;
  const std::string& get_name() const { return name; }
};

void fill_with_name(WithName* x);

void copy_from_const_accessor_in_mixed_conditional_ok(bool c) {
  WithName local;
  fill_with_name(&local);
  std::string m = c ? local.get_name() : "x";
  use_string(m);
}

// `c ? std::move(local.name) : "x"` would avoid the copy
void copy_from_local_field_in_mixed_conditional_bad(bool c) {
  WithName local;
  fill_with_name(&local);
  std::string m = c ? local.name : "x";
  use_string(m);
}

class PathLike {
 public:
  PathLike(const PathLike& other);
  PathLike(PathLike&& other) noexcept;
  PathLike& operator=(PathLike&& other) noexcept;
  PathLike& operator=(const PathLike& other);
  ~PathLike();
  bool has_name() const;
  PathLike parent() const;
  bool operator!=(const PathLike& other) const;

 private:
  char* data_;
  unsigned long size_;
};

// Pulse assumes that the unknown loop condition returns the same value on
// every iteration, so only the path that skips the loop reaches the end of the
// scope of `p`
bool copy_reassigned_in_loop_ok(const PathLike& root) {
  PathLike p = root;
  while (!p.has_name()) {
    p = p.parent();
  }
  return p != root;
}

bool copy_compared_after_loop_bad(const PathLike& root, PathLike& other) {
  PathLike p = root;
  while (!other.has_name()) {
    other = other.parent();
  }
  return p != other;
}

// moving from a reference to `source` would move from an object of the caller
void copy_and_move_lvalue_ref_ok(std::set<int>& source) {
  std::set<int> c = source;
  get_rvalue_ref(std::move(c));
}

int copy_lvalue_ref_bad(std::set<int>& source) {
  std::set<int> c = source;
  return c.size();
}

struct SetHolder {
  std::set<int> field;

  void copy_and_move_field_ok() {
    std::set<int> c = field;
    get_rvalue_ref(std::move(c));
  }

  int copy_field_bad() {
    std::set<int> c = field;
    return c.size();
  }
};

struct NameAndHash {
  std::string name;
  std::string hash;
};

void use_name_and_hash(const NameAndHash& x);

// a reference to `s` would see it moved from
void copy_then_source_moved_ok(const std::string& x) {
  std::string s = x + "a";
  const std::string c = s;
  std::string other(std::move(s));
  use_string(other);
  use_string(c);
}

// a reference to `info.hash` would see it moved from
void copy_of_field_then_owner_moved_ok(const std::string& h) {
  NameAndHash info;
  info.hash = h;
  const std::string c = info.hash;
  NameAndHash other(std::move(info));
  use_name_and_hash(other);
  use_string(c);
}

void copy_of_field_then_other_field_moved_bad(const std::string& h) {
  NameAndHash info;
  info.hash = h;
  const std::string c = info.hash;
  std::string other(std::move(info.name));
  use_string(other);
  use_string(c);
}

void copy_ends_before_source_moved_bad(const std::string& x) {
  std::string s = x + "a";
  {
    const std::string c = s;
    use_string(c);
  }
  std::string other(std::move(s));
  use_string(other);
}

void modify_string_arg(std::string arg) { arg.push_back('a'); }

// moving into the intermediate would leave `info.hash` empty for the move below
void intermediate_copy_of_field_then_field_moved_ok(const std::string& h) {
  NameAndHash info;
  info.hash = h;
  modify_string_arg(info.hash);
  std::string other(std::move(info.hash));
  use_string(other);
}

// moving the whole owner takes the copy's source with it
void intermediate_copy_of_field_then_owner_moved_ok(const std::string& h) {
  NameAndHash info;
  info.hash = h;
  modify_string_arg(info.hash);
  NameAndHash other(std::move(info));
  use_name_and_hash(other);
}

// the move is of a sibling field, so the copy's source is still unused after it
void intermediate_copy_of_field_then_other_field_moved_bad(const std::string& h) {
  NameAndHash info;
  info.hash = h;
  modify_string_arg(info.hash);
  std::string other(std::move(info.name));
  use_string(other);
}

// nothing reads the source after the copy, so the copy really is unnecessary
void intermediate_copy_of_field_unused_bad(const std::string& h) {
  NameAndHash info;
  info.hash = h;
  modify_string_arg(info.hash);
}

#include <cstddef>
#include <forward_list>

struct Record {
  std::vector<int> values;
  std::string name;
  int count;
};

struct RecordAndTag {
  Record record;
  std::string tag;
};

Record make_record();
Record make_known_record() { return Record{std::vector<int>{3, 5, 7}, "abc", 1}; }
RecordAndTag make_known_record_and_tag() {
  return RecordAndTag{Record{std::vector<int>{3, 5, 7}, "abc", 1}, "tag"};
}
void consume_record(Record r);
void consume_record_and_tag(RecordAndTag x);
void consume_values(std::vector<int> v);

// moving `r` into the argument would empty `r.values`, whose size is returned
std::size_t intermediate_copy_then_known_size_returned_ok() {
  Record r = make_known_record();
  consume_record(r);
  return r.values.size();
}

std::size_t intermediate_copy_then_known_length_returned_ok() {
  Record r = make_known_record();
  consume_record(r);
  return r.name.length();
}

bool intermediate_copy_then_known_emptiness_returned_ok() {
  Record r = make_known_record();
  consume_record(r);
  return r.values.empty();
}

std::size_t intermediate_copy_then_nested_known_size_returned_ok() {
  RecordAndTag x = make_known_record_and_tag();
  consume_record_and_tag(x);
  return x.record.values.size();
}

std::size_t intermediate_copy_of_field_then_known_size_returned_ok() {
  Record r = make_known_record();
  consume_values(r.values);
  return r.values.size();
}

std::size_t intermediate_copy_then_size_of_local_returned_ok() {
  Record r{std::vector<int>{3, 5, 7}, "abc", 1};
  consume_record(r);
  return r.values.size();
}

std::size_t intermediate_copy_then_size_returned_through_alias_ok() {
  Record r = make_known_record();
  const std::vector<int>& alias = r.values;
  consume_record(r);
  return alias.size();
}

// the source was checked to be non-empty before the copy
std::size_t intermediate_copy_of_checked_source_then_size_returned_ok() {
  Record r = make_record();
  if (r.values.empty()) {
    return 0;
  }
  consume_record(r);
  return r.values.size();
}

bool intermediate_copy_of_checked_source_then_emptiness_returned_ok() {
  Record r = make_record();
  if (r.name.empty()) {
    return false;
  }
  consume_record(r);
  return r.name.empty();
}

// FP: moving `r` would empty `r.values`, but nothing proves that `r.values` is not empty already
std::size_t FP_intermediate_copy_then_unknown_size_returned_ok() {
  Record r = make_record();
  consume_record(r);
  return r.values.size();
}

// FP: moving `r` would make `r.values` empty, but nothing proves that it is not empty already: the
// model only considers both cases
bool FP_intermediate_copy_then_unknown_emptiness_returned_ok() {
  Record r = make_record();
  consume_record(r);
  return r.values.empty();
}

// FP: the size feeds the result, but only a result returned as it is is matched
std::size_t FP_intermediate_copy_then_known_size_added_ok() {
  Record r = make_known_record();
  consume_record(r);
  return 1 + r.values.size();
}

// FP: `use_string` reads `r.name`, but what a callee does with a const reference is not known here
void FP_intermediate_copy_then_field_passed_by_const_ref_ok() {
  Record r = make_known_record();
  consume_record(r);
  use_string(r.name);
}

// the move copies `r.count`, so the read sees the same value and moving is fine
int intermediate_copy_then_scalar_returned_bad() {
  Record r = make_known_record();
  consume_record(r);
  return r.count;
}

int intermediate_copy_then_no_read_bad() {
  Record r = make_known_record();
  consume_record(r);
  return 0;
}

Record make_record_without_values() { return Record{std::vector<int>(), "", 0}; }

// `r.values` is empty already, so moving `r` leaves the returned result as it was
std::size_t intermediate_copy_then_size_of_empty_field_returned_bad() {
  Record r = make_record_without_values();
  consume_record(r);
  return r.values.size();
}

bool intermediate_copy_then_emptiness_of_empty_field_returned_bad() {
  Record r = make_record_without_values();
  consume_record(r);
  return r.name.empty();
}

// an `int` return may not keep every size apart
int intermediate_copy_then_size_returned_narrowed_bad() {
  Record r = make_known_record();
  consume_record(r);
  return r.values.size();
}

// the returned size is of the vector assigned after the copy
std::size_t intermediate_copy_then_size_of_overwritten_field_returned_bad() {
  Record r = make_known_record();
  consume_record(r);
  r.values.assign(2, 1);
  return r.values.size();
}

// the size is returned on a path that did not make the copy
std::size_t intermediate_copy_then_size_returned_on_other_path_bad(bool take) {
  Record r = make_known_record();
  if (take) {
    consume_record(r);
  }
  if (!take) {
    return r.values.size();
  }
  return 0;
}

// only the copy in the first branch is observed
std::size_t intermediate_copies_in_exclusive_branches_bad(bool observe) {
  Record r = make_known_record();
  if (observe) {
    consume_record(r);
    return r.values.size();
  } else {
    consume_record(r);
    return 0;
  }
}

// `r.name` only shares the prefix `r` with the copied `r.values`, so moving is fine
std::size_t intermediate_copy_of_field_then_sibling_size_returned_bad() {
  Record r = make_known_record();
  consume_values(r.values);
  return r.name.size();
}

struct RecordAndPointer {
  std::vector<int> values;
  Record* other;
};

RecordAndPointer make_record_and_pointer();
void consume_record_and_pointer(RecordAndPointer x);

// the move copies the pointer and leaves what it points to alone
std::size_t intermediate_copy_then_size_returned_through_pointer_member_bad() {
  RecordAndPointer x = make_record_and_pointer();
  consume_record_and_pointer(x);
  return x.other->values.size();
}

struct RecordWithConstValues {
  std::vector<int> values;
  const std::vector<int> fixed;
};

RecordWithConstValues make_record_with_const_values() {
  return RecordWithConstValues{std::vector<int>{1}, std::vector<int>{2, 3}};
}
void consume_record_with_const_values(RecordWithConstValues x);

// a const member is copied by the move, so its size is the same afterwards
std::size_t intermediate_copy_then_size_of_const_member_returned_bad() {
  RecordWithConstValues x = make_record_with_const_values();
  consume_record_with_const_values(x);
  return x.fixed.size();
}

struct NameKeptByHand {
  NameKeptByHand() : name("kept"), values{3, 5, 7} {}
  NameKeptByHand(const NameKeptByHand& other) : name(other.name), values(other.values) {}
  NameKeptByHand(NameKeptByHand&& other) noexcept
      : name(other.name), values(std::move(other.values)) {}
  std::string name;
  std::vector<int> values;
};

NameKeptByHand make_name_kept_by_hand() { return NameKeptByHand(); }
void consume_name_kept_by_hand(NameKeptByHand x);

// the move constructor written by hand copies `x.name`, so it is unchanged
std::size_t intermediate_copy_then_size_of_part_kept_by_hand_returned_bad() {
  NameKeptByHand x = make_name_kept_by_hand();
  consume_name_kept_by_hand(x);
  return x.name.size();
}

struct NameMovedByHand {
  NameMovedByHand() : name("moved"), values{3, 5, 7} {}
  NameMovedByHand(const NameMovedByHand& other) : name(other.name), values(other.values) {}
  NameMovedByHand(NameMovedByHand&& other) noexcept
      : name(std::move(other.name)), values(std::move(other.values)) {}
  std::string name;
  std::vector<int> values;
};

NameMovedByHand make_name_moved_by_hand() { return NameMovedByHand(); }
void consume_name_moved_by_hand(NameMovedByHand x);

// FP: the move constructor written by hand empties `x.name`, but what such a constructor moves is
// not known here
std::size_t FP_intermediate_copy_then_size_of_part_moved_by_hand_returned_ok() {
  NameMovedByHand x = make_name_moved_by_hand();
  consume_name_moved_by_hand(x);
  return x.name.size();
}

// the observations below do not decide what is returned
std::size_t intermediate_copy_then_dead_size_store_bad() {
  Record r = make_known_record();
  consume_record(r);
  std::size_t n = r.values.size();
  n = 0;
  return n;
}

bool intermediate_copy_then_dead_emptiness_store_bad() {
  Record r = make_known_record();
  consume_record(r);
  bool empty = r.values.empty();
  empty = false;
  return empty;
}

std::size_t intermediate_copy_then_dead_size_store_in_loop_bad(bool repeat) {
  Record r = make_known_record();
  consume_record(r);
  std::size_t total = 0;
  for (int i = 0; i < (repeat ? 2 : 1); ++i) {
    std::size_t n = r.values.size();
    n = 0;
    total += n;
  }
  return total;
}

bool intermediate_copy_then_length_compared_to_unreached_bound_bad() {
  Record r = make_known_record();
  consume_record(r);
  return r.name.length() == 17;
}

int intermediate_copy_then_size_compared_to_checked_bound_bad() {
  Record r = make_known_record();
  if (r.values.size() < 100) {
    consume_record(r);
    return r.values.size() < 100;
  }
  return -1;
}

int ignore_size(std::size_t) { return 4; }

int intermediate_copy_then_size_passed_to_ignoring_callee_bad() {
  Record r = make_known_record();
  consume_record(r);
  return ignore_size(r.values.size());
}

std::size_t intermediate_copy_then_size_masked_on_copy_path_bad(bool take) {
  Record r = make_known_record();
  if (take) {
    consume_record(r);
  }
  std::size_t n = r.values.size();
  return take ? 0 : n;
}

std::size_t intermediate_copy_then_alias_size_masked_bad() {
  Record r = make_known_record();
  const std::vector<int>& alias = r.values;
  consume_record(r);
  return alias.size() % 1;
}

struct RecordWithList {
  std::vector<int> values;
  std::forward_list<int> items;
};

void consume_record_with_list(RecordWithList x);

// the empty list stays empty, and its emptiness is not modeled
bool intermediate_copy_then_emptiness_of_empty_list_returned_bad() {
  RecordWithList x{std::vector<int>{3, 5, 7}, std::forward_list<int>()};
  consume_record_with_list(x);
  return x.items.empty();
}

struct RecordHolder {
  Record record;
};

// copies into a field are left as they were: the field does not tell the copy sites apart
std::size_t field_copy_observed_then_copied_again_bad() {
  Record r = make_known_record();
  RecordHolder first{r};
  std::size_t n = first.record.values.size() + r.name.size();
  RecordHolder second{r};
  return n + second.record.values.size();
}

std::size_t field_copies_in_exclusive_branches_bad(bool observe) {
  Record r = make_known_record();
  if (observe) {
    RecordHolder first{r};
    return first.record.values.size() + r.name.size();
  } else {
    RecordHolder second{r};
    return second.record.values.size();
  }
}

// a field does not tell the two copy sites apart, so the size returned after the first copy must
// not hide the second, whose source nothing reads afterwards
std::size_t field_copies_in_exclusive_branches_with_returned_size_bad(bool observe) {
  Record r = make_known_record();
  if (observe) {
    RecordHolder first{r};
    return r.values.size();
  } else {
    RecordHolder second{r};
    return 0;
  }
}

class Text {
 public:
  Text(const Text& other);
  Text(Text&& other) noexcept;
  ~Text();
  bool empty() const;

 private:
  char* data_;
  unsigned long size_;
};

class Document {
 public:
  Document(const Document& other);
  ~Document();
  Document section(int i) const;
  const Text& text() const { return text_; }

 private:
  Text text_;
};

// the temporary returned by `section` is destroyed at the end of the
// declaration of `t`: a reference would dangle
bool copy_from_part_of_temporary_ok(const Document& d) {
  const Text t = d.section(1).text();
  return !t.empty();
}

// the lifetime of the temporary is extended to the one of `s`
bool copy_from_part_of_lifetime_extended_temporary_bad(const Document& d) {
  const Document& s = d.section(1);
  const Text t = s.text();
  return !t.empty();
}

// A class whose move operations copy a shared_ptr member on purpose, so that a
// moved-from object keeps working. The copy is not reported: the same text in a
// class without that contract is a copy worth reporting, and the two cannot be
// told apart.
class SharedStateChannel {
 public:
  SharedStateChannel() : state_(std::make_shared<Arr>()) {}

  SharedStateChannel(SharedStateChannel&& other) noexcept
      : state_(other.state_) {} // move_ctor_copies_shared_ptr_bad_FN

  SharedStateChannel& operator=(SharedStateChannel&& other) noexcept {
    state_ = other.state_; // move_assignment_copies_shared_ptr_bad_FN
    return *this;
  }

 private:
  std::shared_ptr<Arr> state_;
};

// A move operation copying something other than a shared_ptr is still reported.
class MoveCopiesString {
 public:
  MoveCopiesString(MoveCopiesString&& other) noexcept
      : name_(other.name_) {} // move_ctor_copies_string_bad

  MoveCopiesString& operator=(MoveCopiesString&& other) noexcept {
    name_ = other.name_; // move_assignment_copies_string_bad
    return *this;
  }

 private:
  std::string name_;
};

class MoveCopiesVector {
 public:
  MoveCopiesVector(MoveCopiesVector&& other) noexcept
      : items_(other.items_) {} // move_ctor_copies_vector_bad

 private:
  std::vector<int> items_;
};

// Copying a shared_ptr into a field outside a move operation is still reported.
class SetterCopiesSharedPtr {
 public:
  void set_shared_ptr_bad(std::shared_ptr<Arr> p) { state_ = p; }

 private:
  std::shared_ptr<Arr> state_;
};

// A move operation that really moves stays silent.
class MoveMovesSharedPtr {
 public:
  MoveMovesSharedPtr(MoveMovesSharedPtr&& other) noexcept
      : state_(std::move(other.state_)) {}

  MoveMovesSharedPtr& operator=(MoveMovesSharedPtr&& other) noexcept {
    state_ = std::move(other.state_);
    return *this;
  }

 private:
  std::shared_ptr<Arr> state_;
};

// An operator= converting from another type is not the class's own move
// assignment, so the contract above does not apply to it and the copy is
// still reported.
struct SharedStateHolder {
  std::shared_ptr<Arr> state_;
};

class ConvertingAssignCopiesSharedPtr {
 public:
  ConvertingAssignCopiesSharedPtr& operator=(SharedStateHolder&& other) {
    state_ = other.state_; // converting_assignment_copies_shared_ptr_bad
    return *this;
  }

 private:
  std::shared_ptr<Arr> state_;
};

struct ForwardedEvent {
  std::string text;
};

// std::forward only changes the value category of its argument, so a value
// forwarded from a reference parameter is still the caller's object and must
// not be moved out of. Forwarding used to hide where the value came from, so
// these were reported as copies to turn into moves.
ForwardedEvent forward_lvalue_ref_param_ok(std::string& s) {
  return ForwardedEvent{std::forward<std::string&>(s)};
}

template <typename T>
ForwardedEvent forward_generic(T&& t) {
  return ForwardedEvent{std::forward<T>(t)};
}

ForwardedEvent call_forward_generic_with_lvalue_ok(std::string& s) {
  return forward_generic(s);
}

// The same copy written without forwarding is already left alone.
ForwardedEvent lvalue_ref_param_ok(std::string& s) { return ForwardedEvent{s}; }

// A parameter this function owns is still reported: moving out of it is safe.
ForwardedEvent by_value_param_bad(std::string s) { return ForwardedEvent{s}; }

#include <stdlib.h>

namespace exiting_branch {
void abort_unless(bool b) {
  if (!b) {
    exit(1);
  }
}

// the exiting branch used to make the join forget the copy
int copy_then_exit_branch_bad(bool b) {
  auto a = get_a_ref();
  if (b) {
    exit(1);
  }
  return a.arr[0];
}

int copy_then_exiting_call_bad(bool b) {
  auto a = get_a_ref();
  abort_unless(b);
  return a.arr[0];
}

int copy_modified_after_exit_branch_ok(bool b) {
  auto a = get_a_ref();
  if (b) {
    exit(1);
  }
  a.arr[0] = 1;
  return a.arr[0];
}
} // namespace exiting_branch

#include <cstdlib>
#include <new>

namespace assignment_signature {
struct TransferData {
  void* pointer;
  int flags;
};

struct TransferValue {
  TransferData data{nullptr, 0};
  TransferValue() = default;
  ~TransferValue() {
    if (data.flags & 1)
      std::free(data.pointer);
  }
  TransferValue& operator=(TransferValue& source) noexcept {
    if (this != &source) {
      this->~TransferValue();
      new (this) TransferValue();
      data = source.data;
      source.data.flags = 0;
    }
    return *this;
  }
};

struct TransferValue2 {
  TransferData data{nullptr, 0};
  TransferValue2() = default;
  ~TransferValue2() {
    if (data.flags & 1)
      std::free(data.pointer);
  }
  TransferValue2& operator=(TransferValue2& source) noexcept {
    if (this != &source) {
      if (data.flags & 1)
        std::free(data.pointer);
      data = source.data;
      source.data.flags = 0;
    }
    return *this;
  }
};

struct TransferMember {
  TransferValue value;
};
struct TransferMember2 {
  TransferValue2 value;
};
TransferValue make_transfer_value();
TransferValue2 make_transfer_value2();

void transfer_field_ok(TransferMember* member) {
  auto source = make_transfer_value();
  member->value = source;
}

void transfer_field2_ok(TransferMember2* member) {
  auto source = make_transfer_value2();
  member->value = source;
}

struct ConstCopyValue {
  std::string text;
  ConstCopyValue& operator=(const ConstCopyValue& source) {
    text = source.text;
    return *this;
  }
};
struct ConstCopyMember {
  ConstCopyValue value;
};
ConstCopyValue make_const_copy_value();

void copy_assign_const_ref_bad(ConstCopyMember* member) {
  auto source = make_const_copy_value();
  member->value = source;
}

struct CopyAndSwapValue {
  std::string text;
  CopyAndSwapValue& operator=(CopyAndSwapValue source) {
    text.swap(source.text);
    return *this;
  }
};
struct CopyAndSwapMember {
  CopyAndSwapValue value;
};
CopyAndSwapValue make_copy_and_swap_value();

void copy_and_swap_assign_bad(CopyAndSwapMember* member) {
  auto source = make_copy_and_swap_value();
  member->value = source;
}

struct ImplicitCopyValue {
  std::string text;
};
struct ImplicitCopyMember {
  ImplicitCopyValue value;
};
ImplicitCopyValue make_implicit_copy_value();

void implicit_copy_assign_bad(ImplicitCopyMember* member) {
  auto source = make_implicit_copy_value();
  member->value = source;
}

struct NonConstCopyValue {
  std::string text;
  NonConstCopyValue& operator=(NonConstCopyValue& source) {
    text = source.text;
    return *this;
  }
};
struct NonConstCopyMember {
  NonConstCopyValue value;
};
NonConstCopyValue make_nonconst_copy_value();

// The signature rule deliberately gives up assignments that really copy through a non-const
// reference. Their bodies still run normally, but unnecessary-copy tracking declines them.
void FN_nonconst_ref_that_really_copies(NonConstCopyMember* member) {
  auto source = make_nonconst_copy_value();
  member->value = source;
}

struct DeclaredTransferValue {
  std::string text;
  DeclaredTransferValue& operator=(DeclaredTransferValue& source);
};
struct DeclaredTransferMember {
  DeclaredTransferValue value;
};
DeclaredTransferValue make_declared_transfer_value();

// The classification is the same when the non-const assignment body is unavailable.
void declared_transfer_ok(DeclaredTransferMember* member) {
  auto source = make_declared_transfer_value();
  member->value = source;
}

struct DeclaredConstCopyValue {
  std::string text;
  DeclaredConstCopyValue& operator=(const DeclaredConstCopyValue& source);
};
struct DeclaredConstCopyMember {
  DeclaredConstCopyValue value;
};
DeclaredConstCopyValue make_declared_const_copy_value();

void declared_const_copy_bad(DeclaredConstCopyMember* member) {
  auto source = make_declared_const_copy_value();
  member->value = source;
}
} // namespace assignment_signature

namespace implicit_assignment {
struct NonConstCopyMember {
  std::set<int> values;
  NonConstCopyMember& operator=(NonConstCopyMember& source) {
    values = source.values;
    return *this;
  }
};

// The member forces a non-const source reference for the enclosing implicit assignment.
struct ImplicitNonConstCopy {
  NonConstCopyMember member;
};

void implicit_nonconst_copy_assign_bad(ImplicitNonConstCopy source) {
  ImplicitNonConstCopy local;
  local = source;
}

struct TransferMember {
  std::set<int> values;
  TransferMember& operator=(TransferMember& source) {
    values = std::move(source.values);
    return *this;
  }
};

struct ImplicitTransfer {
  TransferMember member;
};

// Known limitation: the compiler-generated exception retains the base copy classification
// although the member's assignment transfers ownership. This is not a new warning.
void FP_implicit_transferring_member_assign(ImplicitTransfer source) {
  ImplicitTransfer local;
  local = source;
}

struct UserDefaultedNonConst {
  NonConstCopyMember member;
  UserDefaultedNonConst& operator=(UserDefaultedNonConst&) = default;
};

// A written '= default' declaration is user-declared, even though its body is generated.
// The non-const signature therefore remains in the deliberately unreported copy family.
void FN_user_defaulted_nonconst_assign(UserDefaultedNonConst source) {
  UserDefaultedNonConst local;
  local = source;
}
} // namespace implicit_assignment

namespace record_return_assignment {
struct TransferValue {
  std::set<int> values;
  TransferValue operator=(TransferValue& source) {
    values = std::move(source.values);
    return TransferValue{};
  }
};
struct TransferHolder {
  TransferValue value;
};
TransferValue make_transfer_value();

// Returning a record adds an ABI output formal; the writable source is still user-declared.
void record_return_transfer_assign_ok(TransferHolder* holder) {
  auto source = make_transfer_value();
  holder->value = source;
}

struct ConstCopyValue {
  std::set<int> values;
  ConstCopyValue operator=(const ConstCopyValue& source) {
    values = source.values;
    return ConstCopyValue{};
  }
};
struct ConstCopyHolder {
  ConstCopyValue value;
};
ConstCopyValue make_const_copy_value();

void record_return_const_copy_assign_bad(ConstCopyHolder* holder) {
  auto source = make_const_copy_value();
  holder->value = source;
}
} // namespace record_return_assignment
