/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <dlfcn.h>
#include <deque>
#include <map>
#include <memory>
#include <optional>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace fresh_guard_examples {

struct Item {
  int value;
};

struct Factory {
  virtual Item* create() = 0;
};

extern Item* opaque_create();
extern int opaque_create_out(Item** out);
extern Item& opaque_slot();
extern Item*& opaque_pointer_slot();
extern int opaque_status();
extern bool opaque_choice();

Item* checked_pointer(Item* pointer) {
  if (!pointer) {
    return nullptr;
  }
  return pointer;
}

std::shared_ptr<Item> checked_shared_pointer(Item* pointer) {
  if (!pointer) {
    return {};
  }
  return std::shared_ptr<Item>(pointer);
}

int opaque_virtual_wrapper_bad(Factory& factory) {
  return checked_pointer(factory.create())->value;
}

int opaque_out_pointer_wrapper_bad() {
  Item* pointer = nullptr;
  opaque_create_out(&pointer);
  return checked_pointer(pointer)->value;
}

int opaque_shared_wrapper_bad() {
  return checked_shared_pointer(opaque_create())->value;
}

Item* registry_find(std::map<int, Item*>& registry, int key) {
  auto found = registry.find(key);
  if (found == registry.end()) {
    return nullptr;
  }
  return found->second;
}

int registry_wrapper_bad(std::map<int, Item*>& registry, int key) {
  return registry_find(registry, key)->value;
}

Item* registry_value_find(std::map<int, Item>& registry, int key) {
  auto found = registry.find(key);
  if (found == registry.end()) {
    return nullptr;
  }
  return &found->second;
}

int registry_value_wrapper_bad(std::map<int, Item>& registry, int key) {
  return registry_value_find(registry, key)->value;
}

Item* sequence_front(std::vector<Item*>& values) {
  if (values.empty()) {
    return nullptr;
  }
  return values.front();
}

int sequence_wrapper_bad(std::vector<Item*>& values) {
  return sequence_front(values)->value;
}

std::shared_ptr<Item> checked_weak_lock(std::weak_ptr<Item>& weak) {
  auto pointer = weak.lock();
  if (!pointer) {
    return {};
  }
  return pointer;
}

int weak_wrapper_bad(std::weak_ptr<Item>& weak) {
  return checked_weak_lock(weak)->value;
}

std::optional<Item> checked_optional(std::optional<Item> value) {
  if (!value.has_value()) {
    return std::nullopt;
  }
  return value;
}

int optional_wrapper_bad(std::optional<Item> value) {
  return checked_optional(value).value().value;
}

extern std::map<int, Item*> global_registry;

Item* global_find(int key) {
  return registry_find(global_registry, key);
}

int global_registry_wrapper_bad(int key) {
  return global_find(key)->value;
}

struct TaggedItem {
  int tag;
  Item* pointer;
};

Item* checked_tag(TaggedItem& tagged) {
  if (tagged.tag != 1) {
    return nullptr;
  }
  return tagged.pointer;
}

int tag_wrapper_bad(TaggedItem& tagged) {
  return checked_tag(tagged)->value;
}

Item* checked_status(Item* pointer, int status) {
  if (status != 0) {
    return nullptr;
  }
  return pointer;
}

int status_wrapper_bad() {
  return checked_status(opaque_create(), opaque_status())->value;
}

struct InitializedRegistry {
  std::map<int, Item*> values;
  Item item{1};

  InitializedRegistry() { values[4] = &item; }

  int read_registered_bad() { return registry_find(values, 4)->value; }
};

extern std::optional<TaggedItem> opaque_tagged_lookup(int tag);

std::optional<Item> find_registered_tag(int tag) {
  auto stored = opaque_tagged_lookup(tag);
  if (!stored.has_value()) {
    return std::nullopt;
  }
  return *checked_tag(stored.value());
}

int registered_tag_wrapper_bad() {
  return find_registered_tag(1).value().value;
}

struct ReadyTable {
  std::map<int, std::deque<std::shared_ptr<Item>>> queues;

  std::shared_ptr<Item> get(int key) {
    auto found = queues.find(key);
    if (found == queues.end() || found->second.empty()) {
      return {};
    }
    return found->second.front();
  }
};

struct ReadyStage {
  virtual ReadyTable& state() = 0;

  int ready_update_bad() { return state().get(1)->value; }
};

struct ModuleState {
  Item* item;
};

extern void* opaque_dictionary_get(const char* key);
extern int opaque_dictionary_has_key(void* dictionary, const char* key);
extern ModuleState* opaque_module_state(void* module);

ModuleState* initialized_module_state() {
  void* module = opaque_dictionary_get("generic_module");
  if (!module || opaque_dictionary_has_key(module, "generic_module") == 0) {
    return nullptr;
  }
  return opaque_module_state(module);
}

int initialized_module_wrapper_bad() {
  return initialized_module_state()->item->value;
}

struct ChildHandle {
  std::weak_ptr<Item> parent;

  std::shared_ptr<Item> checked_parent() { return parent.lock(); }
};

extern std::shared_ptr<ChildHandle> opaque_child_lookup(int handle);

int child_parent_wrapper_bad(int handle) {
  auto child = opaque_child_lookup(handle);
  return child->checked_parent()->value;
}

struct SessionHandle {
  std::weak_ptr<Item> owner;

  std::shared_ptr<Item> checked_owner() { return owner.lock(); }
};

extern std::shared_ptr<SessionHandle> opaque_session_lookup(int handle);

int session_owner_wrapper_bad(int handle) {
  return opaque_session_lookup(handle)->checked_owner()->value;
}

extern std::unordered_map<long, Item> growing_registry;

Item* growing_registry_find(long key) {
  auto found = growing_registry.find(key);
  return found == growing_registry.end() ? nullptr : &found->second;
}

int registered_row_callback_bad(const long* rows, int row) {
  return growing_registry_find(rows[row])->value;
}

static std::unordered_set<int> fixed_registry = {1, 2, 3};

std::optional<int> fixed_registry_find(int key) {
  auto found = fixed_registry.find(key);
  if (found == fixed_registry.end()) {
    return std::nullopt;
  }
  return *found;
}

int static_registry_wrapper_bad() {
  return fixed_registry_find(2).value();
}

// Reporting controls: a direct test keeps its local depth, and a known-null
// argument remains an independent concrete witness.
int direct_null_test_bad() {
  Item* pointer = opaque_create();
  if (!pointer) {
    return pointer->value;
  }
  return 0;
}

int known_null_wrapper_bad() {
  return checked_pointer(nullptr)->value;
}

int unchecked_opaque_pointer_ok() {
  return opaque_create()->value;
}

int checked_allocated_pointer_ok() {
  auto pointer = std::make_unique<Item>();
  return checked_pointer(pointer.get())->value;
}

int real_registry_miss_bad() {
  std::map<int, Item*> empty;
  return registry_find(empty, 7)->value;
}

int real_registry_value_miss_bad() {
  std::map<int, Item> empty;
  return registry_value_find(empty, 7)->value;
}

int real_status_error_bad() {
  Item item{1};
  return checked_status(&item, 1)->value;
}

int real_expired_weak_pointer_bad() {
  std::weak_ptr<Item> empty;
  return checked_weak_lock(empty)->value;
}

Item* checked_allocation() {
  Item* pointer = static_cast<Item*>(std::malloc(sizeof(Item)));
  if (!pointer) {
    return nullptr;
  }
  return pointer;
}

int modeled_allocation_failure_bad() {
  return checked_allocation()->value;
}

// One modeled-null path and one opaque path reach the same access.
// The concrete-null path must keep the finding when the other is conditional.
int mixed_modeled_and_opaque_bad() {
  Item* pointer = opaque_choice() ? nullptr : opaque_create();
  return checked_pointer(pointer)->value;
}

Item* checked_symbol_factory(void* library) {
  void* symbol = dlsym(library, "create_generic_item");
  if (!symbol) {
    return nullptr;
  }
  auto create = reinterpret_cast<Item* (*)()>(symbol);
  return checked_pointer(create());
}

int modeled_symbol_and_opaque_factory_bad(void* library) {
  return checked_symbol_factory(library)->value;
}

int opaque_uninitialized_out_pointer_wrapper_bad() {
  Item* pointer;
  opaque_create_out(&pointer);
  return checked_pointer(pointer)->value;
}

void opaque_output_helper(Item** pointer) {
  opaque_create_out(pointer);
}

int wrapped_opaque_output_bad() {
  Item* pointer = nullptr;
  opaque_output_helper(&pointer);
  return checked_pointer(pointer)->value;
}

int wrapped_uninitialized_opaque_output_bad() {
  Item* pointer;
  opaque_output_helper(&pointer);
  return checked_pointer(pointer)->value;
}

// An explicit function-pointer call is an opaque direct pointer output.
int opaque_function_pointer_wrapper_bad(Item* (*create)()) {
  return checked_pointer(create())->value;
}

// A reference to a slot is not a pointer returned by value.
int reference_output_control_ok() {
  return checked_pointer(&opaque_slot())->value;
}

int loaded_pointer_from_reference_bad() {
  return checked_pointer(opaque_pointer_slot())->value;
}

int output_pointer_then_known_null_bad() {
  Item* pointer;
  opaque_create_out(&pointer);
  pointer = nullptr;
  return checked_pointer(pointer)->value;
}

int output_pointer_then_parameter_bad(Item* input) {
  Item* pointer;
  opaque_create_out(&pointer);
  pointer = input;
  return checked_pointer(pointer)->value;
}

int output_pointer_parameter_null_bad() {
  return output_pointer_then_parameter_bad(nullptr);
}

int output_pointer_then_reference_slot_bad() {
  Item* pointer;
  opaque_create_out(&pointer);
  pointer = opaque_pointer_slot();
  return checked_pointer(pointer)->value;
}

int concrete_empty_optional_bad() {
  std::optional<Item> empty;
  return checked_optional(empty).value().value;
}

// Reporting controls: a callee that tests an opaque value and drops the test
// from its summary does not explain a null or empty value its caller creates.
extern int opaque_status(int* scratch);
extern Item* opaque_create(int* scratch) noexcept;

static int status_bucket() {
  int scratch = 0;
  if (opaque_status(&scratch) < 0) {
    return 1;
  }
  return 2;
}

int classify() {
  int scratch = 0;
  if (opaque_create(&scratch) == nullptr) {
    return 1;
  }
  return 2;
}

int unrelated_opaque_guard_bad() {
  int bucket = status_bucket();
  int* p = nullptr;
  return *p + bucket;
}

int concrete_null_after_unrelated_guard_bad() {
  int tag = classify();
  Item* pointer = nullptr;
  return pointer->value + tag;
}

int empty_optional_after_unrelated_status_guard_bad() {
  int bucket = status_bucket();
  std::optional<Item> empty;
  return empty.value().value + bucket;
}

int empty_optional_after_unrelated_pointer_guard_bad() {
  int tag = classify();
  std::optional<Item> empty;
  return empty.value().value + tag;
}

// Reporting control: the caller tests the wrapper's result itself, so the null
// it then dereferences is one it checked, not one the wrapper left untested.
int local_test_of_wrapped_null_bad() {
  Item* pointer = checked_pointer(opaque_create());
  if (!pointer) {
    return pointer->value;
  }
  return 0;
}

// Known limitation: Pulse gives every value equal to 0 one representative, so a
// null the caller creates on the path where the callee wrote a null output
// after losing its opaque test shares that output's witness and is delayed.
static int classify_with_output(Item** out) {
  int scratch = 0;
  Item* item = opaque_create(&scratch);
  if (item == nullptr) {
    *out = nullptr;
    return 1;
  }
  *out = item;
  return 2;
}

int FN_concrete_null_beside_lost_guard_output_bad() {
  Item* out;
  if (classify_with_output(&out) == 1) {
    Item* pointer = nullptr;
    return pointer->value;
  }
  return 0;
}

const std::string& lookup_or_default(std::map<int, std::string>& values,
                                   int key,
                                   const std::string& fallback) {
  auto found = values.find(key);
  if (found == values.end()) {
    return fallback;
  }
  return found->second;
}

const std::string& stack_escape_control_bad() {
  std::map<int, std::string> empty;
  return lookup_or_default(empty, 3, std::string());
}

int uninitialized_control_bad() {
  int value;
  if (opaque_choice()) {
    return value;
  }
  return 0;
}

int use_after_free_control_bad() {
  Item* pointer = new Item{1};
  delete pointer;
  return pointer->value;
}

} // namespace fresh_guard_examples
