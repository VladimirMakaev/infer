/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <pthread.h>
#include <functional>
#include <memory>
#if __cplusplus >= 201703L
#include <deque>
#include <mutex>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>
#endif

// A local captured by reference in a lambda visitor, then passed by value as its last use: the
// copy is unnecessary. std::visit calls the visitor before it returns, so the lambda cannot run
// after the copy -- unlike a callback handed to code that may keep it. std::visit is an unknown
// call; its visitor's captures stay with the caller only when every operator() it can call is
// known, none of them hands a capture to unknown code or stores it where the caller can reach it,
// and none of them calls back into the caller.

namespace visit_capture {

void take(std::shared_ptr<int> value);
void keep_address(std::shared_ptr<int>* p);
void observe(const std::shared_ptr<int>& p);
void log_event();
void opaque_callback(void* callback);
void store(std::function<void()>&& callback);

struct Slot {
  void* context;
};
void run_later(Slot* slot);
void keep_forever(const void* p);

void no_closure_copy_bad() {
  auto state = std::make_shared<int>(0);
  *state = 1;
  take(state);
}

#if __cplusplus >= 201703L
struct Alpha {};
struct Beta {};
struct Counter {
  int n;
};
struct Box {
  std::shared_ptr<int> p;
};

// a generic lambda, instantiated once per alternative
void visit_generic_two_types_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
}

void visit_generic_one_type_then_copy_bad(const std::variant<Alpha>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
}

void visit_plain_lambda_then_copy_bad(const std::variant<Alpha>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](const Alpha&) { *state = 1; }, choice);
  take(state);
}

void visit_two_variants_then_copy_bad(const std::variant<Alpha, Beta>& x,
                                      const std::variant<Alpha, Beta>& y) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&, auto&&) { *state = 1; }, x, y);
  take(state);
}

// scalar alternatives taken by value
void visit_by_value_scalars_then_copy_bad(const std::variant<int, long>& number) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto n) { *state = static_cast<int>(n); }, number);
  take(state);
}

// a class result, returned through an added parameter
Box visit_returns_class_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  Box box = std::visit(
      [&](auto&&) {
        *state = 1;
        return Box{nullptr};
      },
      choice);
  take(state);
  return box;
}

// a named const visitor
void visit_const_visitor_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  const auto set = [&](auto&&) { *state = 1; };
  std::visit(set, choice);
  take(state);
}

int visit_reads_capture_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  int n = 0;
  std::visit([&](auto&&) { n = *state; }, choice);
  take(state);
  return n;
}

// no lambda: a struct visitor holding a reference, which nothing records as a capture
struct Setter {
  std::shared_ptr<int>& state;
  void operator()(const Alpha&) const { *state = 1; }
  void operator()(const Beta&) const { *state = 2; }
};

void visit_struct_visitor_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit(Setter{state}, choice);
  take(state);
}

void visit_then_copy_used_after_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
  observe(state);
}

// The visitor hands the source, or its address, to unknown code that may keep it and read it
// during [take].
void visit_exports_source_address_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { keep_address(&state); }, choice);
  take(state);
}

void visit_observes_source_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { observe(state); }, choice);
  take(state);
}

// Only one alternative's operator() calls unknown code.
void visit_one_alternative_observes_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit(
      [&](auto&& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>, Beta>) {
          observe(state);
        } else {
          *state = 1;
        }
      },
      choice);
  take(state);
}

// The visitor calls unknown code that is not given the capture; we do not tell the two apart and
// keep the capture escaping, so the copy is not reported.
void FN_visit_calls_unrelated_unknown_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit(
      [&](auto&&) {
        log_event();
        *state = 1;
      },
      choice);
  take(state);
}

// No operator() takes the alternative as it is (it converts int to double).
void visit_converting_visitor_then_copy_ok(const std::variant<int>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](double) { *state = 1; }, choice);
  take(state);
}

void visit_const_converting_visitor_exports_then_copy_ok(const std::variant<int>& choice) {
  auto state = std::make_shared<int>(0);
  const auto vis = [&](double) { keep_address(&state); };
  std::visit(vis, choice);
  take(state);
}

// More combinations of alternatives than we look at.
using Five = std::variant<int, long, char, short, float>;
void visit_const_visitor_too_many_combinations_then_copy_ok(const Five& a, const Five& b) {
  auto state = std::make_shared<int>(0);
  const auto vis = [&](auto, auto) { keep_address(&state); };
  std::visit(vis, a, b);
  take(state);
}

// More than one operator() takes the alternative. C++ calls one of them, but we do not rank them.
// The same generic lambda is instantiated for a const and for a mutable int.
void visit_same_lambda_const_and_mutable_then_copy_ok(std::variant<int>& number) {
  auto state = std::make_shared<int>(0);
  auto set = [&](auto&&) { *state = 1; };
  std::visit(set, std::as_const(number));
  std::visit(set, number);
  take(state);
}

// Visitors holding the lambda. The direct calls instantiate every operator().
template <class F>
struct RefAndConstRef {
  F f;
  void operator()(int&) const { f(); }
  void operator()(const int&) const { f(); }
};

void visit_ref_and_const_ref_overloads_then_copy_ok(std::variant<int>& number) {
  auto state = std::make_shared<int>(0);
  auto set = [&] { *state = 1; };
  RefAndConstRef<decltype(set)> vis{set};
  int i = 0;
  vis(i);
  vis(std::as_const(i));
  std::visit(vis, number);
  take(state);
}

template <class F>
struct RefQualified {
  F f;
  void operator()(const int&) const& { f(); }
  void operator()(const int&) && { f(); }
};

void visit_ref_qualified_overloads_then_copy_ok(const std::variant<int>& number) {
  auto state = std::make_shared<int>(0);
  auto set = [&] { *state = 1; };
  RefQualified<decltype(set)> vis{set};
  vis(0);
  RefQualified<decltype(set)>{set}(0);
  std::visit(vis, number);
  take(state);
}

template <class F>
struct Base {
  F f;
  void operator()(const int&) const { f(); }
};

template <class F>
struct Derived : Base<F> {
  void operator()(const int&) const { this->f(); }
};

void visit_hidden_base_overload_then_copy_ok(const std::variant<int>& number) {
  auto state = std::make_shared<int>(0);
  auto set = [&] { *state = 1; };
  Derived<decltype(set)> vis{{set}};
  vis(0);
  static_cast<const Base<decltype(set)>&>(vis)(0);
  std::visit(vis, number);
  take(state);
}

// A pointer overload does not take a class alternative: only operator()(const Alpha&) is called.
template <class F>
struct RefAndPointer {
  F f;
  void operator()(const Alpha&) const { f(); }
  void operator()(Alpha*) const { f(); }
};

void visit_pointer_overload_not_taken_then_copy_bad(const std::variant<Alpha>& choice) {
  auto state = std::make_shared<int>(0);
  auto set = [&] { *state = 1; };
  RefAndPointer<decltype(set)> vis{set};
  Alpha alpha;
  vis(alpha);
  vis(&alpha);
  std::visit(vis, choice);
  take(state);
}

// a reference wrapper around a named lambda
void visit_reference_wrapper_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  auto set = [&](auto&&) { *state = 1; };
  std::visit(std::ref(set), choice);
  take(state);
}

// a named visitor already handed to code that may keep it
void visit_named_visitor_kept_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  auto set = [&](auto&&) { *state = 1; };
  opaque_callback(&set);
  std::visit(set, choice);
  take(state);
}

// a callback kept by an opaque callee before the visit
void temporary_function_stored_then_visit_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  store(std::function<void()>([&] { *state = 1; }));
  std::visit([&](auto&&) { *state = 2; }, choice);
  take(state);
}

// The visitor modifies the alternative held by the copied variant: the copy is needed.
int visit_modifies_copied_variant_ok(const std::variant<Counter>& counter) {
  auto copy = counter;
  std::visit([](Counter& c) { c.n++; }, copy);
  return std::get<Counter>(copy).n;
}

// The visitor makes a closure that captures the source reachable from the caller (its memory, the
// variant, the result), and the caller then hands it to code that may keep it: the copy is needed.
void visit_stores_closure_in_caller_object_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  Slot slot{nullptr};
  std::visit([&](auto&&) { slot.context = &inner; }, choice);
  run_later(&slot);
  take(state);
}

void visit_returns_closure_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  auto* kept = std::visit([&](auto&&) { return &inner; }, choice);
  keep_forever(kept);
  take(state);
}

void run_later_variant(std::variant<Slot, Beta>* choice);

void visit_registers_closure_in_variant_then_copy_ok(std::variant<Slot, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  std::visit(
      [&](auto& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>, Slot>) {
          alternative.context = &inner;
        }
      },
      choice);
  run_later_variant(&choice);
  take(state);
}

// the caller's container outlives the call
void visit_pushes_closure_into_caller_vector_then_copy_ok(const std::variant<Alpha, Beta>& choice,
                                                          std::vector<const void*>& kept) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  std::visit([&](auto&&) { kept.push_back(&inner); }, choice);
  take(state);
}

// The visitor dereferences a null pointer in this caller on every path: the copy after it is
// dead code.
void visit_always_fails_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  int* p = nullptr;
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state += *p; }, choice);
  take(state);
}

// The visitor calls back into this function. Its operator()s are analysed as on their own (the
// null dereference is latent in each), not cut short by a cycle through this call.
int* recursive_visitor(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          int* p = recursive_visitor(choice);
          if (p == nullptr) {
            int* q = nullptr;
            *q = *state;
          }
        },
        choice);
    take(state);
  }
  return nullptr;
}

// The same with a leak in each operator().
int* recursive_visitor_leaks(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          int* p = recursive_visitor_leaks(choice);
          *state = 1;
        },
        choice);
    take(state);
  }
  return new int(0);
}

// The visitor calls back into this function through code that calls what it is given (a model, a
// function pointer): its operator()s are not analysed from here either.
int* recursive_visitor_through_call_once(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          int* p = nullptr;
          std::once_flag flag;
          std::call_once(flag, [&] { p = recursive_visitor_through_call_once(choice); });
          *p = *state;
        },
        choice);
    take(state);
  }
  return nullptr;
}

int* recursive_visitor_through_function(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          std::function<int*()> f = [&] { return recursive_visitor_through_function(choice); };
          int* p = f();
          *p = *state;
        },
        choice);
    take(state);
  }
  return nullptr;
}

int* recursive_visitor_through_function_of_address(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          std::function<int*(const std::variant<Alpha, Beta>&)> f =
              &recursive_visitor_through_function_of_address;
          int* p = f(choice);
          *p = *state;
        },
        choice);
    take(state);
  }
  return nullptr;
}

std::variant<Alpha, Beta> once_choice;
int* once_result;
int* recursive_visitor_through_pthread_once(const std::variant<Alpha, Beta>& choice);
void once_init() { once_result = recursive_visitor_through_pthread_once(once_choice); }

int* recursive_visitor_through_pthread_once(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          static pthread_once_t once = PTHREAD_ONCE_INIT;
          pthread_once(&once, once_init);
          *once_result = *state;
        },
        choice);
    take(state);
  }
  return nullptr;
}

int* recursive_visitor_through_function_pointer(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  if (choice.index() == 1) {
    std::visit(
        [&](auto&&) {
          int* (*fp)(const std::variant<Alpha, Beta>&) =
              &recursive_visitor_through_function_pointer;
          int* p = fp(choice);
          *p = *state;
        },
        choice);
    take(state);
  }
  return nullptr;
}

// The visitor stores the closure with library code whose model keeps no trace of the stored
// value: the copy is needed as when the closure is stored in caller memory directly.
struct Registry {
  std::function<void()> callback;
  std::deque<const void*> queue;
  std::vector<const void*> kept;
};

void visit_moves_closure_into_function_member_then_copy_ok(const std::variant<Alpha, Beta>& choice,
                                                           Registry& registry) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  std::visit([&](auto&&) { registry.callback = std::move(inner); }, choice);
  take(state);
}

void visit_pushes_closure_into_deque_member_then_copy_ok(const std::variant<Alpha, Beta>& choice,
                                                         Registry& registry) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  std::visit([&](auto&&) { registry.queue.push_back(&inner); }, choice);
  take(state);
}

void visit_inserts_closure_range_then_copy_ok(const std::variant<Alpha, Beta>& choice,
                                              Registry& registry) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  std::visit(
      [&](auto&&) {
        const void* range[1] = {&inner};
        registry.kept.insert(registry.kept.end(), range, range + 1);
      },
      choice);
  take(state);
}

void visit_assigns_closure_copies_then_copy_ok(const std::variant<Alpha, Beta>& choice,
                                               Registry& registry) {
  auto state = std::make_shared<int>(0);
  auto inner = [&] { *state += 1; };
  std::visit([&](auto&&) { registry.kept.assign(2, &inner); }, choice);
  take(state);
}
#endif

} // namespace visit_capture
