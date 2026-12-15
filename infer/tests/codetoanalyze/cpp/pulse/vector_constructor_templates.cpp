/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <string>
#include <type_traits>
#include <utility>
#include <vector>

// A constructor template is not a copy or move constructor, yet it can be the
// best match for constructing a vector element from another element.
namespace vector_constructor_templates {

struct Ranked {
  std::string key;
  int marker;
  Ranked(std::string key, int marker) : key(std::move(key)), marker(marker) {}
  template <class U>
  Ranked(U&& other) : key("template"), marker(7) {}
};

// the template takes a non-const lvalue as `Ranked&`, better than the implicit
// copy constructor's `const Ranked&`
void implicit_mutable_lvalue_bad() {
  std::vector<Ranked> v;
  Ranked item("a", 3);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// the implicit copy constructor is the exact match of a const lvalue
void implicit_const_lvalue_ok() {
  std::vector<Ranked> v;
  const Ranked item("a", 3);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// the implicit move constructor is the exact match of an rvalue
void implicit_rvalue_ok() {
  std::vector<Ranked> v;
  Ranked item("a", 3);
  v.push_back(std::move(item));
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

void implicit_push_lvalue_ok() {
  std::vector<Ranked> v;
  Ranked item("a", 3);
  v.push_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

void implicit_copied_marker_bad() {
  std::vector<Ranked> v;
  const Ranked item("a", 7);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// declaring a copy assignment suppresses the implicit move constructor
struct Assigned {
  std::string key;
  int marker;
  Assigned(std::string key, int marker) : key(std::move(key)), marker(marker) {}
  Assigned& operator=(const Assigned&) = default;
  template <class U>
  Assigned(U&& other) : key("template"), marker(7) {}
};

void implicit_moved_without_move_constructor_bad() {
  std::vector<Assigned> v;
  Assigned item("a", 3);
  v.push_back(std::move(item));
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

void implicit_const_without_move_constructor_ok() {
  std::vector<Assigned> v;
  const Assigned item("a", 3);
  v.push_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// the template changes the string its source points to
struct Relocated {
  std::string key;
  std::string* target;
  explicit Relocated(std::string* target) : target(target) {}
  Relocated& operator=(const Relocated&) = default;
  template <class U>
  Relocated(U&& source) noexcept : target(source.target) {
    (*target)[0] = 'b';
  }
};

// growing the vector relocates the first element with the noexcept template
void implicit_relocate_bad() {
  std::string observed("a"), before("a");
  std::vector<Relocated> v;
  const Relocated item(&observed);
  v.push_back(item);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

void implicit_moved_string_bad() {
  std::string observed("a"), before("a");
  std::vector<Relocated> v;
  Relocated item(&observed);
  v.push_back(std::move(item));
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// with an implicit move constructor, copies and moves never run the template
struct Movable {
  std::string key;
  std::string* target;
  explicit Movable(std::string* target) : target(target) {}
  template <class U>
  Movable(U&& source) noexcept : target(source.target) {
    (*target)[0] = 'b';
  }
};

void implicit_move_keeps_string_ok() {
  std::string observed("a"), before("a");
  std::vector<Movable> v;
  Movable item(&observed);
  v.push_back(std::move(item));
  const Movable other(&observed);
  v.push_back(other);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

void changed_after_push_bad() {
  std::string observed("a"), before("a");
  std::vector<Movable> v;
  Movable item(&observed);
  v.push_back(std::move(item));
  observed[0] = 'b';
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// Defaulted copy and move constructors do not decide either. The copy takes a
// non-const reference, so the template copies const elements, and the move may
// throw, so relocation copies too.
struct Observed {
  std::string key;
  std::string* target;
  explicit Observed(std::string* target) : target(target) {}
  Observed(Observed&) = default;
  Observed(Observed&&) noexcept(false) = default;
  template <class U,
            typename std::enable_if<std::is_same<U, Observed>::value,
                                    int>::type = 0>
  Observed(const U& source) : target(source.target) {
    (*target)[0] = 'b';
  }
};

void const_push_bad() {
  std::string observed("a"), before("a");
  std::vector<Observed> v;
  const Observed item(&observed);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

void relocate_bad() {
  std::string observed("a"), before("a");
  std::vector<Observed> v;
  v.push_back(Observed(&observed));
  v.push_back(Observed(&before));
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

struct DefaultedRanked {
  std::string key;
  int marker;
  DefaultedRanked(std::string key, int marker)
      : key(std::move(key)), marker(marker) {}
  DefaultedRanked(const DefaultedRanked&) = default;
  DefaultedRanked(DefaultedRanked&&) = default;
  template <class U,
            typename std::enable_if<std::is_same<U, DefaultedRanked>::value,
                                    int>::type = 0>
  DefaultedRanked(U& source) : key(source.key), marker(7) {}
};

void mutable_lvalue_bad() {
  std::vector<DefaultedRanked> v;
  DefaultedRanked item("a", 3);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// A template that cannot take the class itself changes nothing: the implicit
// copy constructor runs.
struct PointerOnly {
  std::string key;
  std::uintptr_t marker;
  PointerOnly(std::uintptr_t marker, int) : key("value"), marker(marker) {}
  template <class U>
  explicit PointerOnly(U*) : marker(7) {}
};

void pointer_only_emplace_ok() {
  std::vector<PointerOnly> v;
  PointerOnly item(3, 0);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

void pointer_only_copied_null_bad() {
  std::vector<PointerOnly> v;
  PointerOnly item(0, 0);
  v.emplace_back(item);
  *reinterpret_cast<volatile int*>(v.back().marker) = 1;
}

void pointer_only_const_xvalue_ok() {
  std::vector<PointerOnly> v;
  const PointerOnly item(3, 0);
  v.emplace_back(std::move(item));
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Constrained {
  std::string key;
  int marker;
  Constrained(std::string key, int marker) : key(std::move(key)), marker(marker) {}
  template <class U,
            typename std::enable_if<
                !std::is_same<typename std::decay<U>::type, Constrained>::value,
                int>::type = 0>
  Constrained(U&& other) : key("template"), marker(7) {}
};

void constrained_emplace_lvalue_ok() {
  std::vector<Constrained> v;
  Constrained item("a", 3);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Ranged {
  std::string key;
  int marker;
  Ranged(std::string key, int marker) : key(std::move(key)), marker(marker) {}
  template <class It>
  Ranged(It first, It last) : key(first, last), marker(7) {}
};

void ranged_emplace_lvalue_ok() {
  std::vector<Ranged> v;
  Ranged item("a", 3);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// without a move constructor, neither template constructs or relocates
// elements, so string facts are kept
struct PointerOnlyNoMove {
  std::string key;
  explicit PointerOnlyNoMove(int) {}
  PointerOnlyNoMove& operator=(const PointerOnlyNoMove&) = default;
  template <class U>
  explicit PointerOnlyNoMove(U*) {}
};

void pointer_only_push_keeps_string_ok() {
  std::string observed("a"), before("a");
  std::vector<PointerOnlyNoMove> v;
  PointerOnlyNoMove item(0);
  v.push_back(item);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

struct ConstrainedAssigned {
  std::string key;
  explicit ConstrainedAssigned(std::string key) : key(std::move(key)) {}
  ConstrainedAssigned& operator=(const ConstrainedAssigned&) = default;
  template <class U,
            typename std::enable_if<
                !std::is_same<typename std::decay<U>::type,
                              ConstrainedAssigned>::value,
                int>::type = 0>
  ConstrainedAssigned(U&& other) : key("template") {}
};

void constrained_push_rvalue_keeps_string_ok() {
  std::string observed("a"), before("a");
  std::vector<ConstrainedAssigned> v;
  ConstrainedAssigned item("x");
  v.push_back(std::move(item));
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

struct RangedAssigned {
  std::string key;
  explicit RangedAssigned(std::string key) : key(std::move(key)) {}
  RangedAssigned& operator=(const RangedAssigned&) = default;
  template <class It>
  RangedAssigned(It first, It last) : key(first, last) {}
};

void ranged_relocate_keeps_string_ok() {
  std::string observed("a"), before("a");
  std::vector<RangedAssigned> v;
  const RangedAssigned item("x");
  v.push_back(item);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// an empty vector relocates no element: the const lvalue is copied
void empty_vector_push_keeps_string_ok() {
  std::string observed("a"), before("a");
  std::vector<Relocated> v;
  v.reserve(2);
  const Relocated item(&observed);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// trivially copyable, but the pushed rvalue runs the template
struct TriviallyCopyable {
  std::string* target;
  TriviallyCopyable(std::string* target, int) : target(target) {}
  TriviallyCopyable& operator=(const TriviallyCopyable&) = default;
  template <class U>
  TriviallyCopyable(U&& source) noexcept : target(source.target) {
    (*target)[0] = 'b';
  }
};
static_assert(std::is_trivially_copyable<TriviallyCopyable>::value, "");

void trivially_copyable_moved_bad() {
  std::string observed("a"), before("a");
  std::vector<TriviallyCopyable> v;
  TriviallyCopyable item(&observed, 0);
  v.push_back(std::move(item));
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// a volatile lvalue binds to the template only
struct VolatileSource {
  std::string key;
  int marker;
  explicit VolatileSource(int marker) : marker(marker) {}
  template <class U>
  explicit VolatileSource(U&&, int = 0) : marker(7) {}
};

void volatile_lvalue_bad() {
  std::vector<VolatileSource> v;
  volatile VolatileSource item(3);
  v.emplace_back(item);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// no template: the exact copy constructor for a non-const lvalue is chosen
struct TwoCopies {
  int* p;
  explicit TwoCopies(int* p) : p(p) {}
  TwoCopies(const TwoCopies&) : p(nullptr) {}
  TwoCopies(TwoCopies& other) : p(other.p) {}
  ~TwoCopies() { p = nullptr; }
};

void mutable_copy_constructor_ok(int* valid) {
  std::vector<TwoCopies> v;
  TwoCopies item(valid);
  v.emplace_back(item);
  if (!v.back().p && valid) {
    int* p = nullptr;
    *p = 1;
  }
}

// A template instantiated for the class elsewhere is not what a vector
// selects: here it needs a second argument, so the copy constructor runs.
struct TwoArgs {
  std::string key;
  std::uintptr_t marker;
  explicit TwoArgs(std::uintptr_t marker) : key("key"), marker(marker) {}
  template <class U>
  TwoArgs(U&&, int) : key("template"), marker(7) {}
};

int two_arg_construction(TwoArgs& source) { return TwoArgs(source, 1).marker; }

void two_arg_template_copies_null_bad() {
  TwoArgs value(0);
  std::vector<TwoArgs> v;
  v.emplace_back(value);
  *reinterpret_cast<volatile int*>(v.back().marker) = 1;
}

void two_arg_template_copies_ok() {
  TwoArgs value(3);
  std::vector<TwoArgs> v;
  v.emplace_back(value);
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// the template takes only const rvalues: a mutable rvalue is copied
struct ConstOnly {
  std::string key;
  std::uintptr_t marker;
  explicit ConstOnly(std::uintptr_t marker) : key("key"), marker(marker) {}
  ConstOnly& operator=(const ConstOnly&) = default;
  template <class U,
            typename std::enable_if<std::is_same<U, const ConstOnly>::value,
                                    int>::type = 0>
  ConstOnly(U&&) : key("template"), marker(7) {}
};

int const_rvalue_construction(const ConstOnly& source) {
  return ConstOnly(std::move(source)).marker;
}

void const_only_template_copies_null_bad() {
  ConstOnly value(0);
  std::vector<ConstOnly> v;
  v.emplace_back(std::move(value));
  *reinterpret_cast<volatile int*>(v.back().marker) = 1;
}

void const_only_template_copies_ok() {
  ConstOnly value(3);
  std::vector<ConstOnly> v;
  v.emplace_back(std::move(value));
  if (v.back().marker == 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// Relocation runs the template only when it does not throw: otherwise
// std::move_if_noexcept selects the implicit copy constructor.
template <bool NoThrow>
struct Watch {
  std::string key;
  std::string* target;
  explicit Watch(std::string* target) : target(target) {}
  Watch& operator=(const Watch&) = default;
  template <class U>
  Watch(U&& source) noexcept(NoThrow) : target(source.target) {
    (*target)[0] = 'b';
  }
};

void throwing_construction(Watch<false>& source) {
  Watch<false> witness(std::move(source));
}

// the vector holds one element in room for one, so reserving two relocates it
void reserve_relocates_via_copy_ok() {
  std::string observed("a"), before("a");
  std::vector<Watch<false>> v;
  const Watch<false> item(&observed);
  v.push_back(item);
  v.reserve(2);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

void push_relocates_via_copy_ok() {
  std::string observed("a"), before("a");
  std::vector<Watch<false>> v;
  const Watch<false> item(&observed);
  v.push_back(item);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

void reserve_relocates_via_template_bad() {
  std::string observed("a"), before("a");
  std::vector<Watch<true>> v;
  const Watch<true> item(&observed);
  v.push_back(item);
  v.reserve(2);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// a vector with room for the element relocates none
void reserved_second_push_ok() {
  std::string observed("a"), before("a");
  std::vector<Watch<true>> v;
  v.reserve(2);
  const Watch<true> item(&observed);
  v.push_back(item);
  v.push_back(item);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

void reserve_within_capacity_ok() {
  std::string observed("a"), before("a");
  std::vector<Watch<true>> v;
  v.reserve(2);
  const Watch<true> item(&observed);
  v.push_back(item);
  v.reserve(1);
  if (observed != before) {
    int* p = nullptr;
    *p = 1;
  }
}

// relocation still runs the throwing copy constructor
struct ScalarReserve {
  int marker;
  static bool fail;
  explicit ScalarReserve(int marker) : marker(marker) {}
  ScalarReserve(const ScalarReserve& other) : marker(other.marker) {
    if (fail) {
      throw 1;
    }
  }
  template <class U>
  ScalarReserve(U&&, int) : marker(7) {}
};
bool ScalarReserve::fail = false;

int two_arg_scalar_construction(ScalarReserve& source) {
  return ScalarReserve(std::move(source), 1).marker;
}

void reserve_copy_throws_bad() {
  ScalarReserve::fail = false;
  std::vector<ScalarReserve> v;
  v.push_back(ScalarReserve(3));
  ScalarReserve::fail = true;
  try {
    v.reserve(v.capacity() + 1);
  } catch (int) {
    int* p = nullptr;
    *p = 1;
  }
}
} // namespace vector_constructor_templates
