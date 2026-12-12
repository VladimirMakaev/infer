/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#if __cplusplus >= 201703L

#include <set>
#include <type_traits>
#include <variant>
#include <vector>

// A snapshot taken because a callee writes through a reference parameter is reported as an
// unnecessary copy when the callee dispatches the write through an `overloaded{...}` visitor --
// the usual idiom of a struct that inherits several lambdas' operator() via using-declarations.
//
// The trigger is that visitor, NOT std::visit. Through std::visit the write stays visible for an
// ordinary struct visitor, for a single generic lambda and for a monomorphic lambda, and reaching
// the same write inline with std::get_if, with no visitor at all, is fine too; all four are below
// as controls and all four are silent. Only the inherited-lambda visitor loses the write. Why it
// does is not established here: this file pins the shape that reports and fences it with the
// neighbouring shapes that do not, so that a fix can be aimed at the right thing and proved
// against it.

namespace unnecessary_copy_visit {

struct AddOp {
  int sig;
};

struct NopOp {
  int unused;
};

using Op = std::variant<AddOp, NopOp>;
using OneOp = std::variant<AddOp>;

template <class... Ts>
struct overloaded : Ts... {
  using Ts::operator()...;
};
template <class... Ts>
overloaded(Ts...) -> overloaded<Ts...>;

// `written` is modified here, but the write is dispatched through an `overloaded{...}` visitor.
// That write does not reach this procedure's summary.
void overloaded_visit_writer(const std::vector<Op>& body, std::set<int>& written) {
  for (const auto& op : body) {
    std::visit(overloaded{
                   [&](const AddOp& a) { written.insert(a.sig); },
                   [&](const NopOp&) {},
               },
               op);
  }
}

// The snapshot is required: overloaded_visit_writer modifies the set it is given, so dropping the
// copy would write through to the caller's `written`, which is a visible side effect on a
// by-reference parameter. Pulse reports the copy anyway, because the callee's summary records no
// write to its second parameter.
bool FP_snapshot_across_overloaded_visitor_ok(const std::vector<Op>& body,
                                              std::set<int>& written,
                                              int probe) {
  auto body_w = written;
  overloaded_visit_writer(body, body_w);
  return body_w.count(probe) > 0;
}

// ---------------------------------------------------------------------------
// Controls. Each writes the same parameter in the same loop and is correctly left alone, so the
// row above is pinned to the inherited-lambda visitor rather than to std::visit, to lambdas, or
// to the snapshot shape. All four must stay silent.
// ---------------------------------------------------------------------------

// std::visit with an ordinary struct visitor: no lambda, no inheritance.
struct StructVisitor {
  std::set<int>& out;
  void operator()(const AddOp& a) const { out.insert(a.sig); }
  void operator()(const NopOp&) const {}
};

void struct_visit_writer(const std::vector<Op>& body, std::set<int>& written) {
  for (const auto& op : body) {
    std::visit(StructVisitor{written}, op);
  }
}

bool snapshot_across_struct_visitor_ok(const std::vector<Op>& body,
                                       std::set<int>& written,
                                       int probe) {
  auto body_w = written;
  struct_visit_writer(body, body_w);
  return body_w.count(probe) > 0;
}

// std::visit with a single generic lambda: a lambda, but no `overloaded` and no inheritance.
void generic_lambda_visit_writer(const std::vector<Op>& body, std::set<int>& written) {
  for (const auto& op : body) {
    std::visit(
        [&](auto&& arg) {
          if constexpr (std::is_same_v<std::decay_t<decltype(arg)>, AddOp>) {
            written.insert(arg.sig);
          }
        },
        op);
  }
}

bool snapshot_across_generic_lambda_ok(const std::vector<Op>& body,
                                       std::set<int>& written,
                                       int probe) {
  auto body_w = written;
  generic_lambda_visit_writer(body, body_w);
  return body_w.count(probe) > 0;
}

// std::visit with a monomorphic lambda over a one-alternative variant: the simplest lambda
// through visit there is.
void mono_lambda_visit_writer(const std::vector<OneOp>& body, std::set<int>& written) {
  for (const auto& op : body) {
    std::visit([&](const AddOp& a) { written.insert(a.sig); }, op);
  }
}

bool snapshot_across_mono_lambda_ok(const std::vector<OneOp>& body,
                                    std::set<int>& written,
                                    int probe) {
  auto body_w = written;
  mono_lambda_visit_writer(body, body_w);
  return body_w.count(probe) > 0;
}

// The same write reached with std::get_if, with no visitor and no dispatch at all.
void direct_writer(const std::vector<Op>& body, std::set<int>& written) {
  for (const auto& op : body) {
    if (const AddOp* a = std::get_if<AddOp>(&op)) {
      written.insert(a->sig);
    }
  }
}

bool snapshot_direct_ok(const std::vector<Op>& body,
                        std::set<int>& written,
                        int probe) {
  auto body_w = written;
  direct_writer(body, body_w);
  return body_w.count(probe) > 0;
}

} // namespace unnecessary_copy_visit

#include <functional>
#include <memory>

// std::visit calls its visitor before returning and keeps no reference to it, so a variable the
// visitor captures by reference does not escape through the call: a later copy of it that nothing
// uses afterwards is still unnecessary.
namespace unnecessary_copy_after_visit {

struct First {};
struct Second {};
using Choice = std::variant<First, Second>;

struct State {
  int kind = 0;
  std::vector<int> payload;
};

class Registry {
 public:
  // keeps a copy of the owner it is given in a member container
  std::shared_ptr<State> add(std::shared_ptr<State> state) {
    if (!state) {
      return nullptr;
    }
    states_.push_back(state);
    return state;
  }

  std::shared_ptr<State> add_after_visit_bad(const Choice& choice) {
    auto state = std::make_shared<State>();
    std::visit(
        [&](auto&& alternative) {
          using T = std::decay_t<decltype(alternative)>;
          state->kind = std::is_same_v<T, First> ? 1 : 2;
        },
        choice);
    return add(state);
  }

  std::shared_ptr<State> add_moved_after_visit_ok(const Choice& choice) {
    auto state = std::make_shared<State>();
    std::visit(
        [&](auto&& alternative) {
          using T = std::decay_t<decltype(alternative)>;
          state->kind = std::is_same_v<T, First> ? 1 : 2;
        },
        choice);
    return add(std::move(state));
  }

  // the same copy without any visit is reported too
  std::shared_ptr<State> add_without_visit_bad() {
    auto state = std::make_shared<State>();
    state->kind = 1;
    return add(state);
  }

 private:
  std::vector<std::shared_ptr<State>> states_;
};

// no body: may keep the callback and call it later
void keep_callback(const std::function<void()>& callback);

// A callee without a body may keep the callback and run it after the copy, when it would see the
// moved-from owner: the copy is needed.
std::shared_ptr<State> copy_after_kept_callback_ok(Registry& registry) {
  auto state = std::make_shared<State>();
  keep_callback([&]() { state->kind = 3; });
  return registry.add(state);
}

// no body
void run_kept_callbacks();
void read_owner(const std::shared_ptr<State>* owner);

// The visitor itself hands a callback capturing the owner to a callee without a body, which may run
// it after the copy: the copy is needed.
std::shared_ptr<State> copy_after_visitor_keeps_callback_ok(Registry& registry,
                                                           const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { keep_callback([&]() { state->kind = 3; }); }, choice);
  auto result = registry.add(state);
  run_kept_callbacks();
  return result;
}

// The visitor returns the owner's address, which is read after the copy: the copy is needed.
std::shared_ptr<State> copy_after_visit_returns_alias_ok(Registry& registry,
                                                        const Choice& choice) {
  auto state = std::make_shared<State>();
  auto alias = std::visit([&](auto&&) { return &state; }, choice);
  auto result = registry.add(state);
  read_owner(alias);
  return result;
}

namespace other {
struct Choice {};
// no body, and not std::visit: may keep the callback
void visit(const std::function<void()>& callback, const Choice& choice);
} // namespace other

std::shared_ptr<State> copy_after_other_visit_ok(Registry& registry,
                                                const other::Choice& choice) {
  auto state = std::make_shared<State>();
  other::visit([&]() { state->kind = 3; }, choice);
  auto result = registry.add(state);
  run_kept_callbacks();
  return result;
}

// The visitors below make the owner observable after the visit, each in its own way, so the copy
// taken after the visit is needed: moving instead would let a later reader see the moved-from owner.

// no bodies
void check(const std::shared_ptr<State>& owner);
extern const std::shared_ptr<State>* g_owner;
void read_global_owner();

struct Holder {
  const std::shared_ptr<State>* owner = nullptr;
};
void read_holder(const Holder& holder);

// stores a callback capturing the owner into a std::function of the caller
std::shared_ptr<State> copy_after_visitor_stores_callback_ok(Registry& registry,
                                                            const Choice& choice) {
  auto state = std::make_shared<State>();
  std::function<void()> deferred;
  std::visit([&](auto&&) { deferred = [&]() { check(state); }; }, choice);
  auto result = registry.add(state);
  deferred();
  return result;
}

// stores the owner's address into a struct of the caller
std::shared_ptr<State> copy_after_visitor_stores_address_ok(Registry& registry,
                                                           const Choice& choice) {
  auto state = std::make_shared<State>();
  Holder holder;
  std::visit([&](auto&&) { holder.owner = &state; }, choice);
  auto result = registry.add(state);
  read_holder(holder);
  return result;
}

class Keeper {
 public:
  // stores the owner's address into a member, through the captured [this]
  std::shared_ptr<State> copy_after_visitor_stores_into_member_ok(Registry& registry,
                                                                 const Choice& choice) {
    auto state = std::make_shared<State>();
    std::visit([&](auto&&) { last_ = &state; }, choice);
    auto result = registry.add(state);
    read_last();
    return result;
  }

  void read_last() const; // no body

 private:
  const std::shared_ptr<State>* last_ = nullptr;
};

// hands the owner's address to a function pointer
std::shared_ptr<State> copy_after_visitor_calls_function_pointer_ok(
    Registry& registry, const Choice& choice, void (*keep)(const std::shared_ptr<State>*)) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { keep(&state); }, choice);
  auto result = registry.add(state);
  run_kept_callbacks();
  return result;
}

// stores the owner's address into a global
std::shared_ptr<State> copy_after_visitor_stores_global_ok(Registry& registry,
                                                          const Choice& choice) {
  auto state = std::make_shared<State>();
  std::visit([&](auto&&) { g_owner = &state; }, choice);
  auto result = registry.add(state);
  read_global_owner();
  return result;
}

struct Out {
  const std::shared_ptr<State>** where;
};
using Slot = std::variant<Out, First>;

// writes the owner's address through a pointer held by the visited alternative
std::shared_ptr<State> copy_after_visitor_writes_through_alternative_ok(Registry& registry) {
  auto state = std::make_shared<State>();
  const std::shared_ptr<State>* seen = nullptr;
  Slot slot{Out{&seen}};
  std::visit(
      [&](const auto& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>, Out>) {
          *alternative.where = &state;
        }
      },
      slot);
  auto result = registry.add(state);
  read_owner(seen);
  return result;
}

} // namespace unnecessary_copy_after_visit

#endif
