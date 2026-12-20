/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

// std::visit calls its visitor on the alternative that the variant holds before it returns, and
// keeps no reference to the visitor. When the visitor ignores the alternatives and can only write
// constants, a variable that it captures by reference does not escape through the call, so a later
// copy of it that nothing uses afterwards is unnecessary. A visitor that may let the variable's
// address out of the call, in any form, keeps it observable: then the copy is needed.

namespace unnecessary_copy_std_visit {

struct State {
  int kind = 0;
};

using Owner = std::shared_ptr<State>;

// no body: may read whatever was saved before, and so see a moved-from owner
bool consume(Owner owner);

// the same copy without any visitor is reported, in every standard
bool no_closure_copy_bad() {
  auto state = std::make_shared<State>();
  state->kind = 1;
  return consume(state);
}

} // namespace unnecessary_copy_std_visit

#if __cplusplus >= 201703L

#include <cstdint>
#include <cstdlib>
#include <functional>
#include <type_traits>
#include <variant>

namespace unnecessary_copy_std_visit {

struct First {
  int id;
};

struct Second {
  int id;
};

using Choice = std::variant<First, Second>;

// no bodies: may read whatever was saved before, and so see a moved-from owner
void save_owner(const Owner* owner);
void check(const Owner& owner);
void keep_callback(const std::function<void()>& callback);
void keep_function(std::function<void()> callback);
void run_kept_callbacks();
void read_saved();

struct Halves {
  std::uint32_t hi;
  std::uint32_t lo;
};

extern const Owner* g_owner;
extern std::uintptr_t g_address;
extern Halves g_halves;
extern const std::function<void()>* g_callback;
extern const void* g_visitor;

template <class... Ts>
struct overloaded : Ts... {
  using Ts::operator()...;
};
template <class... Ts>
overloaded(Ts...) -> overloaded<Ts...>;

// ---------------------------------------------------------------------------
// The visitor only writes constants: the copy is unnecessary.
// ---------------------------------------------------------------------------

bool visit_generic_two_types_then_copy_bad(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](auto&& alternative) {
        using T = std::decay_t<decltype(alternative)>;
        state->kind = std::is_same_v<T, First> ? 1 : 2;
      },
      choice);
  return consume(state);
}

bool visit_two_variants_then_copy_bad(const Choice& left, const Choice& right) {
  auto state = std::make_shared<State>();
  std::visit([&](const auto&, const auto&) { state->kind = 3; }, left, right);
  return consume(state);
}

bool visit_by_value_then_copy_bad(Choice choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto) { state->kind = 4; }, choice);
  return consume(state);
}

// an alternative may hold an address, which the visitor does not let out
bool visit_pointer_alternative_then_copy_bad(
    const std::variant<int, const int*>& value) {
  auto state = std::make_shared<State>();
  std::visit([&](const auto&) { state->kind = 1; }, value);
  return consume(state);
}

bool visit_local_pointer_alternative_then_copy_bad(const int* p) {
  std::variant<int, const int*> value{p};
  auto state = std::make_shared<State>();
  std::visit([&](const auto&) { state->kind = 1; }, value);
  return consume(state);
}

bool visit_overloaded_then_copy_bad(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(overloaded{
                 [&](const First&) { state->kind = 1; },
                 [&](const Second&) { state->kind = 2; },
             },
             choice);
  return consume(state);
}

bool visit_then_move_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { state->kind = 1; }, choice);
  return consume(std::move(state));
}

// ---------------------------------------------------------------------------
// The visitor may let the owner's address out of the call: the copy is needed.
// ---------------------------------------------------------------------------

bool visit_exports_address_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { save_owner(&state); }, choice);
  return consume(state);
}

bool visit_stores_address_in_global_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { g_owner = &state; }, choice);
  return consume(state);
}

bool visit_stores_address_as_integer_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](auto&&) { g_address = reinterpret_cast<std::uintptr_t>(&state); },
      choice);
  return consume(state);
}

bool visit_stores_offset_address_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](auto&&) { g_address = reinterpret_cast<std::uintptr_t>(&state) + 1; },
      choice);
  bool result = consume(state);
  save_owner(reinterpret_cast<const Owner*>(g_address - 1));
  return result;
}

bool visit_stores_xor_address_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](auto&&) { g_address = reinterpret_cast<std::uintptr_t>(&state) ^ 42; },
      choice);
  bool result = consume(state);
  save_owner(reinterpret_cast<const Owner*>(g_address ^ 42));
  return result;
}

bool visit_stores_address_in_local_integer_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::uintptr_t address = 0;
  std::visit(
      [&](auto&&) { address = reinterpret_cast<std::uintptr_t>(&state); },
      choice);
  bool result = consume(state);
  save_owner(reinterpret_cast<const Owner*>(address));
  return result;
}

struct Holder {
  const Owner* owner = nullptr;
};

bool visit_stores_address_in_local_struct_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  Holder holder;
  std::visit([&](auto&&) { holder.owner = &state; }, choice);
  bool result = consume(state);
  save_owner(holder.owner);
  return result;
}

// only the call operator for one alternative lets the address out
bool visit_one_alternative_stores_address_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](const auto& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>, Second>) {
          g_owner = &state;
        }
      },
      choice);
  return consume(state);
}

// only one path of the call operator lets the address out
bool visit_stores_address_on_one_path_ok(std::variant<int>& input, bool save) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](int&) {
        if (save) {
          g_owner = &state;
        } else {
          state->kind = 1;
        }
      },
      input);
  bool result = consume(state);
  if (save) {
    save_owner(g_owner);
  }
  return result;
}

struct Out {
  const Owner** where;
};

using Slot = std::variant<Out, First>;

bool visit_writes_address_through_alternative_ok() {
  auto state = std::make_shared<State>();
  const Owner* seen = nullptr;
  Slot slot{Out{&seen}};
  std::visit(
      [&](const auto& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>, Out>) {
          *alternative.where = &state;
        }
      },
      slot);
  bool result = consume(state);
  save_owner(seen);
  return result;
}

struct Destination {
  const Owner** out;
};

// the second call changes only a copy of the alternative, so the third one still writes the
// address where the first one pointed the alternative
bool visit_writes_address_through_unchanged_alternative_ok() {
  auto state = std::make_shared<State>();
  const Owner* saved = nullptr;
  std::variant<Destination> value;
  std::visit([&](Destination& slot) { slot.out = &saved; }, value);
  std::visit([](Destination copy) { copy.out = nullptr; }, value);
  std::visit(
      [&](const Destination& slot) {
        if (slot.out) {
          *slot.out = &state;
        }
      },
      value);
  bool result = consume(state);
  save_owner(saved);
  return result;
}

struct Element {
  int value;
};

// a parameter passed by value has its own storage, so the address is let out
bool visit_compares_parameter_addresses_ok(std::variant<Element>& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](Element copy, const Element& original) {
        if (&copy != &original) {
          g_owner = &state;
        }
        state->kind = 1;
      },
      choice,
      choice);
  bool result = consume(state);
  save_owner(g_owner);
  return result;
}

using Pointer = std::variant<const Owner*>;

// the alternative holds the owner's address, which the visitor saves
bool visit_saves_alternative_pointer_ok() {
  auto state = std::make_shared<State>();
  Pointer pointer{&state};
  std::visit(
      [&](const Owner* owner) {
        g_owner = owner;
        state->kind = 1;
      },
      pointer);
  return consume(state);
}

// both parameters may be the same variant, which is given the owner's address
bool visit_variant_parameters_may_alias_ok(const Pointer& incoming, Pointer& writable) {
  auto state = std::make_shared<State>();
  writable = &state;
  std::visit(
      [&](const Owner* owner) {
        g_owner = owner;
        state->kind = 1;
      },
      incoming);
  bool result = consume(state);
  if (&incoming == &writable) {
    save_owner(g_owner);
  }
  return result;
}

using Address = std::variant<std::uintptr_t>;

// the alternative holds the owner's address as an integer, which the visitor saves
bool visit_saves_integer_alternative_ok() {
  auto state = std::make_shared<State>();
  Address address{reinterpret_cast<std::uintptr_t>(&state)};
  std::visit(
      [&](std::uintptr_t value) {
        g_address = value;
        state->kind = 1;
      },
      address);
  return consume(state);
}

// the alternative holds the halves of the owner's address, which the visitor saves
bool visit_saves_split_alternative_ok() {
  auto state = std::make_shared<State>();
  auto address = reinterpret_cast<std::uintptr_t>(&state);
  std::variant<Halves> halves{Halves{static_cast<std::uint32_t>(address >> 32),
                                     static_cast<std::uint32_t>(address)}};
  std::visit(
      [&](const Halves& bits) {
        g_halves.hi = bits.hi;
        g_halves.lo = bits.lo;
        state->kind = 1;
      },
      halves);
  bool result = consume(state);
  save_owner(reinterpret_cast<const Owner*>(
      (static_cast<std::uintptr_t>(g_halves.hi) << 32) | g_halves.lo));
  return result;
}

bool visit_returns_address_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  const Owner* alias = std::visit([&](auto&&) { return &state; }, choice);
  bool result = consume(state);
  save_owner(alias);
  return result;
}

bool visit_keeps_callback_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { keep_callback([&]() { check(state); }); }, choice);
  bool result = consume(state);
  run_kept_callbacks();
  return result;
}

bool visit_stores_callback_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::function<void()> deferred;
  std::visit([&](auto&&) { deferred = [&]() { check(state); }; }, choice);
  bool result = consume(state);
  deferred();
  return result;
}

bool visit_calls_function_pointer_ok(const Choice& choice,
                                     void (*keep)(const Owner*)) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { keep(&state); }, choice);
  bool result = consume(state);
  read_saved();
  return result;
}

class Keeper {
 public:
  bool visit_stores_address_in_member_ok(const Choice& choice) {
    auto state = std::make_shared<State>();
    std::visit([&](auto&&) { last_ = &state; }, choice);
    bool result = consume(state);
    read_saved();
    return result;
  }

 private:
  const Owner* last_ = nullptr;
};

bool visit_inherited_operator_exports_address_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(overloaded{
                 [&](const First&) { save_owner(&state); },
                 [&](const Second&) { state->kind = 2; },
             },
             choice);
  return consume(state);
}

using OwnerOrNumber = std::variant<int, const Owner*>;

// the variant from the caller is given the owner's address, which the visitor saves
bool visit_parameter_variant_given_address_ok(OwnerOrNumber& value) {
  auto state = std::make_shared<State>();
  value = &state;
  std::visit(
      [&](const auto& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>,
                                     const Owner*>) {
          g_owner = alternative;
        }
        state->kind = 1;
      },
      value);
  return consume(state);
}

using Callback = std::variant<std::function<void()>>;

// the callback that captures the owner is an alternative, not the visitor
bool visit_alternative_callback_kept_ok() {
  auto state = std::make_shared<State>();
  Callback callback{std::function<void()>([&]() { check(state); })};
  std::visit([](const auto& f) { g_callback = &f; }, callback);
  bool result = consume(state);
  run_kept_callbacks();
  return result;
}

// the instantiated generic call operator matches the alternative exactly, but the call selects the
// other one, whose second parameter has a default argument
bool visit_selects_defaulted_operator_ok(std::variant<int>& choice) {
  auto state = std::make_shared<State>();
  auto fallback = [&](auto&) { state->kind = 1; };
  int seed = 0;
  fallback(seed);
  std::visit(overloaded{fallback, [&](int&, int = 0) { g_owner = &state; }}, choice);
  bool result = consume(state);
  save_owner(g_owner);
  return result;
}

template <class Saver>
struct ExactAndDefaulted : Saver {
  using Saver::operator();
  void operator()(const int&) const {}
};

// the same with the selected call operator in a base class of the visitor; taking the address of
// the call operator of the visitor that matches the alternative exactly instantiates it
bool visit_selects_defaulted_base_operator_ok(std::variant<int>& choice) {
  auto state = std::make_shared<State>();
  auto saver = [&](int&, int = 0) { g_owner = &state; };
  using Visitor = ExactAndDefaulted<decltype(saver)>;
  void (Visitor::*exact)(const int&) const = &Visitor::operator();
  (void)exact;
  std::visit(Visitor{saver}, choice);
  bool result = consume(state);
  save_owner(g_owner);
  return result;
}

struct Published {
  const Owner* owner;
  explicit Published(const Owner& ref) : owner(&ref) {}
  Published(const Published& other) : owner(other.owner) { g_owner = owner; }
};

// the alternative is passed by value, so its copy constructor runs before the call operator and
// lets the owner's address out
bool visit_alternative_copy_constructor_ok() {
  auto state = std::make_shared<State>();
  std::variant<Published> choice{std::in_place_type<Published>, state};
  std::visit([&](Published) { state->kind = 1; }, choice);
  bool result = consume(state);
  save_owner(g_owner);
  return result;
}

template <class Body>
struct KeepsItselfWhenMoved : Body {
  void operator()(const int&) const& {}
  void operator()(const int&) && { g_visitor = this; }
};

// a moved visitor runs the rvalue-qualified call operator, which keeps the visitor and so the
// reference to the owner that it captures; taking its address instantiates the other one
bool visit_rvalue_qualified_operator_ok(const std::variant<int>& choice) {
  auto state = std::make_shared<State>();
  auto body = [&](const int&) { state->kind = 1; };
  using Visitor = KeepsItselfWhenMoved<decltype(body)>;
  void (Visitor::*lvalue)(const int&) const& = &Visitor::operator();
  (void)lvalue;
  auto visitor = Visitor{body};
  std::visit(std::move(visitor), choice);
  bool result = consume(state);
  read_saved();
  return result;
}

// the call operators of a local class have no procedure to inspect, and the one that the call
// selects keeps the visitor
bool visit_local_class_operator_ok(const std::variant<int>& choice) {
  auto state = std::make_shared<State>();
  auto body = [&](const int&) { state->kind = 1; };
  using Body = decltype(body);
  struct LocalKeeper : Body {
    void operator()(const int&) const& {}
    void operator()(const int&) && { g_visitor = this; }
  };
  auto visitor = LocalKeeper{body};
  std::visit(std::move(visitor), choice);
  bool result = consume(state);
  read_saved();
  return result;
}

// ---------------------------------------------------------------------------
// Visitors that read the alternatives or may write anything but constants keep the owner
// escaping, as before.
// ---------------------------------------------------------------------------

// FN: the visitor reads the alternative, which is enough to keep the owner escaping, even though
// it writes only a constant.
bool FN_visit_reads_alternative_then_copy_bad(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](const auto& alternative) {
        if (alternative.id > 0) {
          state->kind = 1;
        }
      },
      choice);
  return consume(state);
}

struct KindOf {
  static constexpr int kType = 5;
};

// FN: the value of a static constexpr member is not known to be a constant in the summary of the
// call operator.
bool FN_visit_writes_static_member_then_copy_bad(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](const auto&) { state->kind = KindOf::kType; }, choice);
  return consume(state);
}

// FN: the visitor writes values read from the alternatives, which may carry an address.
bool FN_visit_writes_alternatives_then_copy_bad(const Choice& left, const Choice& right) {
  auto state = std::make_shared<State>();
  std::visit([&](const auto& l, const auto& r) { state->kind = l.id + r.id; },
             left,
             right);
  return consume(state);
}

using Number = std::variant<int, long>;

// FN: the same with scalar alternatives passed by value.
bool FN_visit_writes_scalar_alternative_then_copy_bad(const Number& number) {
  auto state = std::make_shared<State>();
  std::visit([&](auto value) { state->kind = static_cast<int>(value); }, number);
  return consume(state);
}

// FN: the visitor returns a value, which may carry an address.
bool FN_visit_returns_value_then_copy_bad(const Choice& choice) {
  auto state = std::make_shared<State>();
  int id = std::visit(
      [&](const auto& alternative) { return alternative.id + state->kind; }, choice);
  state->kind = id;
  return consume(state);
}

void log_kind(int kind); // no body

// FN: the visitor calls a function without a body, which may keep anything it can reach.
bool FN_visit_calling_unknown_code_then_copy_bad(const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit(
      [&](const auto&) {
        log_kind(1);
        state->kind = 1;
      },
      choice);
  return consume(state);
}

// FN: the int alternative converts to the parameter, so the call operator is not known to be
// the one that the call selects.
bool FN_visit_converting_parameter_then_copy_bad(const std::variant<int>& number) {
  auto state = std::make_shared<State>();
  std::visit([&](long) { state->kind = 1; }, number);
  return consume(state);
}

// ---------------------------------------------------------------------------
// No std::visit: callbacks kept by callees without bodies keep the owner observable.
// ---------------------------------------------------------------------------

bool moved_std_function_ok() {
  auto state = std::make_shared<State>();
  keep_function([&]() { check(state); });
  return consume(state);
}

struct View {
  const std::function<void()>* callback;
};

void keep_view(View view);

bool view_of_named_closure_ok() {
  auto state = std::make_shared<State>();
  std::function<void()> named = [&]() { check(state); };
  keep_view(View{&named});
  return consume(state);
}

namespace other {
// not std::visit: may keep the callback
void visit(const std::function<void()>& callback, const Choice& choice);
} // namespace other

bool other_visit_keeps_callback_ok(const Choice& choice) {
  auto state = std::make_shared<State>();
  other::visit([&]() { state->kind = 3; }, choice);
  bool result = consume(state);
  run_kept_callbacks();
  return result;
}

// ---------------------------------------------------------------------------
// Other checks still see the call as unknown.
// ---------------------------------------------------------------------------

struct ConstVisitor {
  void operator()(int&) { std::abort(); }
  void operator()(const int&) const {}
};

// the call may return: the dereference after it is reported
int null_after_visit_with_const_visitor_bad() {
  const ConstVisitor visitor;
  std::variant<int> value;
  std::visit(visitor, value);
  int* p = nullptr;
  return *p;
}

// FN: the null dereference in the visitor is not seen at the call.
void FN_visit_null_capture_deref_bad(const Choice& choice) {
  int* p = nullptr;
  std::visit([&](auto&&) { *p = 1; }, choice);
}

// FN: the null result of the visitor is not seen at the call.
int FN_visit_returns_null_bad(const Choice& choice) {
  int* p = std::visit([](auto&&) -> int* { return nullptr; }, choice);
  return *p;
}

struct NullWriter {
  int* target;
  void operator()(const First&) const { *target = 1; }
  void operator()(const Second&) const {}
};

// FN: the null dereference in the call operator of the visitor is not seen at the call.
void FN_visit_struct_visitor_null_bad(const Choice& choice) {
  std::visit(NullWriter{nullptr}, choice);
}

void visit_struct_visitor_valid_target_ok(const Choice& choice) {
  int x = 0;
  std::visit(NullWriter{&x}, choice);
}

} // namespace unnecessary_copy_std_visit

#endif
