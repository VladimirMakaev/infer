/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#include <string>
#include <utility>
#include <vector>

namespace callback_snapshots {
using Callback = void (*)();
void consume_count(unsigned long) {}
void externally_defined_callback();
void opaque_call();
void log_event();
bool should_notify();
void relay_callback() { opaque_call(); }
void effect_free_callback() {}
void invoke(Callback callback) {
  if (callback) {
    callback();
  }
}
// Takes a callable but never invokes or forwards it.
void inspect(Callback) { log_event(); }
// Known helpers: one reads the vector it is given, one ignores it.
unsigned long count_callbacks(const std::vector<Callback>& callbacks) {
  return callbacks.size();
}
void ignore_callbacks(const std::vector<Callback>&) { log_event(); }

struct Registry {
  std::vector<Callback> callbacks_;

  // A callback can unregister callbacks through hidden state. Borrowing would
  // invalidate the cached range iterators, even without another load of
  // callbacks.
  void opaque_callback_snapshot_ok() {
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      if (callback) {
        callback();
      }
    }
  }

  void known_mutation_snapshot_ok() {
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      callbacks_.clear();
      if (callback) {
        callback();
      }
    }
  }

  void last_use_before_callback_bad(Callback callback) {
    {
      const auto callbacks = callbacks_;
      consume_count(callbacks.size());
    }
    if (callback) {
      callback();
    }
  }

  // Lexical lifetime alone is not a reason to retain the snapshot.
  void same_scope_last_use_before_callback_bad(Callback callback) {
    const auto callbacks = callbacks_;
    consume_count(callbacks.size());
    if (callback) {
      callback();
    }
  }

  static void pure_callback() {}
  void known_pure_callback_bad() {
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      pure_callback();
      consume_count(callback != nullptr);
    }
  }

  // The registered function has a known body without effects: invoking it
  // through the snapshot cannot change callbacks_.
  unsigned long known_pure_registered_callback_bad() {
    callbacks_.clear();
    callbacks_.push_back(effect_free_callback);
    const auto callbacks = callbacks_;
    if (!callbacks.empty()) {
      if (const auto callback = callbacks.front()) {
        callback();
      }
    }
    return callbacks.size();
  }

  // The snapshot holds only functions registered here. An iterator reads an
  // element at an unknown position, so the target is not resolved, but it
  // cannot come from the caller: the advice stays, as it does here for a pure
  // registered function.
  void known_pure_registered_callback_in_loop_bad() {
    callbacks_.clear();
    callbacks_.push_back(effect_free_callback);
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      if (callback) {
        callback();
      }
    }
  }

  // Same for a pointer to a static member function, which is not resolved.
  unsigned long known_pure_static_member_callback_bad() {
    callbacks_.clear();
    callbacks_.push_back(pure_callback);
    const auto callbacks = callbacks_;
    if (!callbacks.empty()) {
      if (const auto callback = callbacks.front()) {
        callback();
      }
    }
    return callbacks.size();
  }

  // Limitation: for the same reason the advice also stays when the function
  // registered here, unresolved in the loop, has unknown effects.
  void FP_unresolved_registered_target_in_loop_snapshot_ok() {
    callbacks_.clear();
    callbacks_.push_back(externally_defined_callback);
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      if (callback) {
        callback();
      }
    }
  }

  // Resolving a function's name does not provide a summary of its effects.
  unsigned long named_target_without_body_snapshot_ok() {
    callbacks_.clear();
    callbacks_.push_back(externally_defined_callback);
    const auto callbacks = callbacks_;
    if (!callbacks.empty()) {
      if (const auto callback = callbacks.front()) {
        callback();
      }
    }
    return callbacks.size();
  }

  // The callback has a summary, but it contains an unresolved nested effect.
  unsigned long named_relay_snapshot_ok() {
    callbacks_.clear();
    callbacks_.push_back(relay_callback);
    const auto callbacks = callbacks_;
    if (!callbacks.empty()) {
      if (const auto callback = callbacks.front()) {
        callback();
      }
    }
    return callbacks.size();
  }

  // Repeated summary effects must survive an earlier import of the same skipped
  // callee.
  unsigned long primed_relay_snapshot_ok() {
    callbacks_.clear();
    callbacks_.push_back(relay_callback);
    relay_callback();
    const auto callbacks = callbacks_;
    if (!callbacks.empty()) {
      if (const auto callback = callbacks.front()) {
        callback();
      }
    }
    return callbacks.size();
  }

  // Limitation: a summary does not record that the known relay invokes its
  // unresolved argument, so the snapshot keeps its borrowing advice.
  void FP_indirect_relay_snapshot_ok() {
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      invoke(callback);
    }
  }

  // Passing the callable to a helper that only logs is no invocation.
  unsigned long passed_not_invoked_bad() {
    const auto snapshot = callbacks_;
    if (snapshot.empty()) {
      return 0;
    }
    const auto callback = snapshot.front();
    inspect(callback);
    return snapshot.size();
  }

  // The callback only uses a function pointer already loaded from the
  // snapshot, and the final read is of the current source with or without the
  // copy: borrowing stays safe.
  unsigned long source_size_after_callback_bad() {
    const auto snapshot = callbacks_;
    if (!snapshot.empty()) {
      if (const auto callback = snapshot.front()) {
        callback();
      }
    }
    return callbacks_.size();
  }

  // Paired case: the snapshot's own size is read after the callback.
  unsigned long snapshot_size_after_callback_snapshot_ok() {
    const auto snapshot = callbacks_;
    if (!snapshot.empty()) {
      if (const auto callback = snapshot.front()) {
        callback();
      }
    }
    return snapshot.size();
  }

#if __cplusplus >= 201703L
  // An identity function only returns its argument: it reads nothing, so
  // borrowing stays safe. (C++17: cpp/pulse-11 builds this file as C++11.)
  void identity_after_callback_bad() {
    const auto snapshot = callbacks_;
    if (!snapshot.empty()) {
      if (const auto callback = snapshot.front()) {
        callback();
      }
    }
    (void)std::as_const(snapshot);
  }
#endif

  // Limitation: a known helper's read of the snapshot is not visible in its
  // summary, so the advice stays although the callback may change callbacks_.
  unsigned long FP_known_reader_after_callback_ok() {
    const auto snapshot = callbacks_;
    if (!snapshot.empty()) {
      if (const auto callback = snapshot.front()) {
        callback();
      }
    }
    return count_callbacks(snapshot);
  }

  // Paired case: the known helper ignores the snapshot it is given.
  void ignoring_helper_after_callback_bad() {
    const auto snapshot = callbacks_;
    if (!snapshot.empty()) {
      if (const auto callback = snapshot.front()) {
        callback();
      }
    }
    ignore_callbacks(snapshot);
  }

  void disjoint_mutation_bad(std::vector<int>& other) {
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      other.clear();
      consume_count(callback != nullptr);
    }
  }

  void iterator_alias_snapshot_ok() {
    const auto callbacks = callbacks_;
    const auto* alias = &callbacks;
    for (auto iterator = alias->begin(); iterator != alias->end(); ++iterator) {
      const auto callback = *iterator;
      if (callback) {
        callback();
      }
    }
  }

  unsigned long later_observation_snapshot_ok(bool invoke) {
    const auto callbacks = callbacks_;
    if (invoke && !callbacks.empty() && callbacks.front()) {
      callbacks.front()();
    }
    return callbacks.size();
  }

  // A call and a later read on mutually exclusive paths must not be combined
  // into a fictitious use-after-callback witness by non-disjunctive timestamps.
  void mutually_exclusive_last_use_bad(bool invoke) {
    const auto callbacks = callbacks_;
    if (invoke) {
      if (!callbacks.empty() && callbacks.front()) {
        callbacks.front()();
      }
    } else {
      consume_count(callbacks.size());
    }
  }

  // The callback only needs the scalar function pointer read before invocation.
  // Subsequent unrelated scalar/disjoint-object calls do not read the snapshot.
  void last_use_then_unrelated_calls_bad(std::vector<int>& other) {
    const auto callbacks = callbacks_;
    if (!callbacks.empty() && callbacks.front()) {
      callbacks.front()();
    }
    consume_count(0);
    consume_count(other.size());
  }

  void mutation_then_restoration_snapshot_ok() {
    const auto callbacks = callbacks_;
    callbacks_.clear();
    callbacks_ = callbacks;
    for (const auto callback : callbacks) {
      if (callback) {
        callback();
      }
    }
  }
};

struct ContextRegistry {
  using ContextCallback = void (*)(ContextRegistry*);
  std::vector<ContextCallback> callbacks_;
  void explicit_context_snapshot_ok() {
    const auto callbacks = callbacks_;
    for (const auto callback : callbacks) {
      if (callback) {
        callback(this);
      }
    }
  }
};

struct FunctionRegistry {
  std::vector<std::function<void()>> callbacks_;
  void callable_object_snapshot_ok() {
    const auto callbacks = callbacks_;
    for (const auto& callback : callbacks) {
      if (callback) {
        callback();
      }
    }
  }

  // Limitation: the target of a std::function registered here is not resolved
  // through the copied vector, and it cannot come from the caller, so the
  // advice stays although the target's effects are unknown.
  unsigned long FP_named_function_wrapper_snapshot_ok() {
    callbacks_.clear();
    callbacks_.push_back(externally_defined_callback);
    const auto callbacks = callbacks_;
    if (!callbacks.empty()) {
      const auto& callback = callbacks.front();
      if (callback) {
        callback();
      }
    }
    return callbacks.size();
  }
};

struct Handler {
  std::function<void()> on_event_;

  // The callable may reset on_event_ while it runs: a borrowed reference would
  // destroy the object being invoked, even with no use after the call.
  void callable_receiver_snapshot_ok() {
    const auto on_event = on_event_;
    if (on_event) {
      on_event();
    }
  }
};

struct Entry {
  Callback callback;
  int* value;
};

struct EntryRegistry {
  std::vector<Entry> entries_;

  // Both fields are loaded before the callback runs. Clearing entries_ cannot
  // change the loaded pointer, so reading its pointee does not need the copy.
  int detached_pointer_after_callback_bad() {
    const auto entries = entries_;
    if (entries.empty()) {
      return 0;
    }
    const Callback callback = entries.front().callback;
    int* const value = entries.front().value;
    if (callback) {
      callback();
    }
    return *value;
  }

  // Paired case: the entry reference stays live across the callback, and the
  // field read through it afterwards reads the snapshot.
  int entry_field_reference_across_callback_snapshot_ok() {
    const auto entries = entries_;
    if (entries.empty()) {
      return 0;
    }
    const Entry& entry = entries.front();
    if (entry.callback) {
      entry.callback();
    }
    return *entry.value;
  }
};

struct ValueRegistry;
void inspect_registry(const ValueRegistry& registry);

// A function object whose call operator is declared but not defined here.
struct RegistryInspector {
  void operator()(const ValueRegistry& registry) const;
};

struct ValueRegistry {
  using Notify = void (*)(ValueRegistry*);
  std::vector<int> values_;
  Notify on_change_;
  std::function<void(const ValueRegistry&)> on_inspect_;

  // Paired case: the opaque function only gets a route to const, so it is taken
  // not to change values_ while the element reference is live (as for argument
  // havoc; mutable members, const_cast or a separate writable alias would break
  // that contract unseen).
  int const_route_across_opaque_call_bad() {
    const auto values = values_;
    if (values.empty()) {
      return 0;
    }
    const int& first = values.front();
    inspect_registry(*this);
    return first;
  }

  // Same through a std::function whose target is not known here.
  int const_route_across_function_object_bad() {
    const auto values = values_;
    if (values.empty()) {
      return 0;
    }
    const int& first = values.front();
    on_inspect_(*this);
    return first;
  }

  // Same through a std::function holding a known function object whose call
  // operator is opaque.
  int const_route_across_functor_bad() {
    const std::function<void(const ValueRegistry&)> inspect =
        RegistryInspector{};
    const auto values = values_;
    if (values.empty()) {
      return 0;
    }
    const int& first = values.front();
    inspect(*this);
    return first;
  }

  // The element reference stays live across a callback that can reach
  // values_, so a borrowed snapshot could be cleared under it.
  int element_reference_across_callback_snapshot_ok() {
    const auto values = values_;
    if (values.empty()) {
      return 0;
    }
    const int& first = values.front();
    if (on_change_) {
      on_change_(this);
    }
    return first;
  }
};

int read_value(const int* value);

struct DataRegistry {
  std::vector<const int*> values_;

  // The pointer handed to the opaque function is data, not a callback, and it
  // gives no route to values_: borrowing stays safe.
  unsigned long opaque_data_pointer_bad() {
    const auto snapshot = values_;
    if (snapshot.empty()) {
      return 0;
    }
    const int* value = snapshot.front();
    if (value != nullptr) {
      read_value(value);
    }
    return snapshot.size();
  }
};

struct SharedEntry {
  Callback callback;
  std::shared_ptr<int> value;
};

struct SharedEntryRegistry {
  std::vector<SharedEntry> entries_;

  // The local shared_ptr keeps the value alive by itself: clearing entries_
  // during the callback cannot free it, so the snapshot is not needed.
  int detached_shared_pointer_after_callback_bad() {
    const auto entries = entries_;
    if (entries.empty() || !entries.front().value) {
      return 0;
    }
    const Callback callback = entries.front().callback;
    const std::shared_ptr<int> value = entries.front().value;
    if (callback) {
      callback();
    }
    return *value;
  }
};

// The caller owns the registry, so a callback can reach it through hidden state
// although only a pointer is passed.
void pointer_formal_source_snapshot_ok(Registry* registry) {
  const auto callbacks = registry->callbacks_;
  for (const auto callback : callbacks) {
    if (callback) {
      callback();
    }
  }
}

// The pointer formal is rebound to a local registry that never escapes, so the
// callback stored in it cannot clear it through the caller.
void rebound_pointer_formal_bad(Registry* registry, Callback callback) {
  Registry local;
  local.callbacks_.push_back(callback);
  registry = &local;
  const auto callbacks = registry->callbacks_;
  for (const auto value : callbacks) {
    if (value) {
      value();
    }
  }
  consume_count(registry != nullptr);
}

// The callback has no way to reach this local registration vector.
void local_unescaped_source_bad(Callback callback) {
  std::vector<Callback> source{callback};
  const auto callbacks = source;
  for (const auto value : callbacks) {
    if (value) {
      value();
    }
  }
}

void publish_source(std::vector<Callback>*);
void local_escaped_source_ok(Callback callback) {
  std::vector<Callback> source{callback};
  publish_source(&source);
  const auto callbacks = source;
  for (const auto value : callbacks) {
    if (value) {
      value();
    }
  }
}

struct ScriptHost;
bool run_script(ScriptHost* host,
                const std::string& handler,
                const std::string& argument);

struct ScriptExtension {
  ScriptHost* host_;
  std::string handler_;

  // Limitation: the script can unbind this extension and reset handler_ while
  // it runs, so the handler it receives by reference must be a copy. But it
  // reaches handler_ only through host_'s hidden state, and an opaque callee
  // given the snapshot is no callback from it, so the advice stays.
  bool FP_script_reference_argument_snapshot_ok(const std::string& argument) {
    const auto handler = handler_;
    return run_script(host_, handler, argument);
  }

  // Same-scope control: the copy is last used before the script runs.
  bool script_after_last_use_bad(const std::string& argument) {
    const auto handler = handler_;
    consume_count(handler.size());
    return run_script(host_, argument, argument);
  }
};

// Borrowing obligations must not suppress a different (move) remedy: the
// source is an owned local that is not used after the assignment.
void owned_source_move_advice_bad(Callback callback) {
  std::vector<Callback> source{callback};
  std::vector<Callback> callbacks;
  callbacks = source;
  for (const auto value : callbacks) {
    if (value) {
      value();
    }
  }
}

struct Owner {
  std::vector<int> values_;
};
void ignore_owner(Owner&) { log_event(); }

// The known callee only calls an opaque logger, which gets no route to this
// unescaped local owner: borrowing stays safe.
unsigned long ignored_owner_snapshot_bad() {
  Owner owner;
  owner.values_.push_back(1);
  const auto snapshot = owner.values_;
  ignore_owner(owner);
  return snapshot.size();
}

unsigned long unrelated_unknown_call_bad() {
  std::string source = "local value";
  const auto snapshot = source;
  opaque_call();
  return snapshot.size();
}

void cheap_callback_handle_ok(Callback callback) {
  const auto snapshot = callback;
  if (snapshot) {
    snapshot();
  }
}

struct BudgetRegistry {
  std::vector<Callback> callbacks_;

  // Disjunct budget control: every iteration either runs a callback from the
  // snapshot or reads the snapshot, so many states differ only in whether a
  // callback ran. That must not cost disjuncts: the null dereference after the
  // loop is reported as without this change. (The bound is unknown so that the
  // loop exit is reached at every iteration.)
  int callback_or_read_arms_then_null_bad(int rounds) {
    const auto snapshot = callbacks_;
    unsigned long reads = 0;
    for (int i = 0; i < rounds; i++) {
      if (should_notify()) {
        if (!snapshot.empty() && snapshot.front()) {
          snapshot.front()();
        }
      } else {
        reads += snapshot.size();
      }
    }
    consume_count(reads);
    int* pointer = nullptr;
    return *pointer;
  }
};

struct ObservedRegistry {
  std::vector<Callback> callbacks_;
  std::function<unsigned long(const std::vector<Callback>&)> read_snapshot_;

  // A callback from the snapshot may change callbacks_, then an opaque function
  // object reads the snapshot: a borrowed one would be the changed source.
  unsigned long function_object_read_after_callback_snapshot_ok() {
    const auto snapshot = callbacks_;
    if (!snapshot.empty()) {
      if (const auto callback = snapshot.front()) {
        callback();
      }
    }
    return read_snapshot_(snapshot);
  }

  // Paired case: the function object reads the snapshot before any callback.
  unsigned long function_object_read_before_callback_bad(Callback callback) {
    const auto snapshot = callbacks_;
    const unsigned long size = read_snapshot_(snapshot);
    if (callback) {
      callback();
    }
    return size;
  }
};

using Query = int (*)();
int query_state() __attribute__((const));
int poll_state();
// Wrappers with bodies: one only calls a function declared const, one calls a
// function with unknown effects.
int registered_query() { return query_state(); }
int polled_query() { return poll_state(); }

struct QueryRegistry {
  std::vector<Query> queries_;

  // The registered wrapper's only skipped call is declared const: it has no
  // side effects either, so borrowing stays safe.
  unsigned long effect_free_wrapper_registered_callback_bad() {
    queries_.clear();
    queries_.push_back(registered_query);
    const auto queries = queries_;
    int result = 0;
    if (!queries.empty()) {
      if (const auto registered = queries.front()) {
        result = registered();
      }
    }
    return result + queries.size();
  }

  // Paired case: the wrapper's skipped call has unknown effects.
  unsigned long opaque_wrapper_registered_callback_snapshot_ok() {
    queries_.clear();
    queries_.push_back(polled_query);
    const auto queries = queries_;
    int result = 0;
    if (!queries.empty()) {
      if (const auto registered = queries.front()) {
        result = registered();
      }
    }
    return result + queries.size();
  }

  // The registered function is declared const: it has no side effects, so it
  // cannot change queries_ and borrowing stays safe.
  unsigned long effect_free_registered_callback_bad() {
    queries_.clear();
    queries_.push_back(query_state);
    const auto queries = queries_;
    int result = 0;
    if (!queries.empty()) {
      if (const auto registered = queries.front()) {
        result = registered();
      }
    }
    return result + queries.size();
  }

  // Paired case: nothing is known about the registered function.
  unsigned long opaque_registered_callback_snapshot_ok() {
    queries_.clear();
    queries_.push_back(poll_state);
    const auto queries = queries_;
    int result = 0;
    if (!queries.empty()) {
      if (const auto registered = queries.front()) {
        result = registered();
      }
    }
    return result + queries.size();
  }
};

using Release = void (*)(int*);
void release_value(int* value) { delete value; }

// Memory-safety controls around calls through function pointers while a
// snapshot is tracked: the snapshot is read before the call, and these results
// do not change.
struct SafetyRegistry {
  std::vector<Callback> callbacks_;

  void null_callback_with_snapshot_bad() {
    const auto snapshot = callbacks_;
    consume_count(snapshot.size());
    Callback callback = nullptr;
    callback();
  }

  // The allocation handed to the release function is not leaked.
  void resolved_release_with_snapshot_bad() {
    const auto snapshot = callbacks_;
    consume_count(snapshot.size());
    Release release = release_value;
    release(new int(1));
  }

  // Nor when the release function is not known.
  void unresolved_release_with_snapshot_bad(Release release) {
    const auto snapshot = callbacks_;
    consume_count(snapshot.size());
    release(new int(1));
  }

  // The callback never sees this allocation: it is leaked.
  void leak_across_callback_with_snapshot_bad(Callback callback) {
    const auto snapshot = callbacks_;
    int* leaked = new int(1);
    consume_count(snapshot.size());
    if (callback) {
      callback();
    }
    consume_count(leaked != nullptr);
  }
};

// Memory-safety controls must keep reporting: this change only rejects copy
// advice.
int invalidated_iterator_bad(std::vector<int>& source) {
  if (source.empty()) {
    return 0;
  }
  auto iterator = source.begin();
  source.clear();
  return *iterator;
}

void null_pointer_bad() {
  int* pointer = nullptr;
  *pointer = 1;
}
} // namespace callback_snapshots
