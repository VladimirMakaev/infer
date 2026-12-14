/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <map>
#include <memory>
#include <unordered_map>
#include <utility>

namespace unordered_map_keys {

struct Service {
  int value;
  int run() const { return value; }
};

using Registry = std::unordered_map<int, std::shared_ptr<Service>>;

int registered_same_procedure_ok() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int missing_empty_bad() {
  Registry registry;
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int missing_key_nonempty_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  auto it = registry.find(2);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int erased_registered_key_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  registry.erase(1);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int present_key_null_payload_bad() {
  Registry registry;
  registry[1] = nullptr;
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int arbitrary_registry_unguarded_bad(const Registry& registry) {
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int arbitrary_registry_guard_ok(const Registry& registry) {
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service ? service->run() : 0;
}

int replaced_with_null_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  registry[1] = nullptr;
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int direct_storage_control_ok() {
  std::shared_ptr<Service> slot;
  slot = std::make_shared<Service>();
  Service* service = slot.get();
  return service->run();
}

// The key is not a constant, and only constant keys are tracked: the lookup
// can still miss.
int FP_registered_symbolic_key_ok(int key) {
  Registry registry;
  registry[key] = std::make_shared<Service>();
  auto it = registry.find(key);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int registered_ordered_ok() {
  std::map<int, std::shared_ptr<Service>> registry;
  registry[1] = std::make_shared<Service>();
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int count_registered_ok() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  if (registry.count(1) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int count_missing_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  if (registry.count(2) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int count_after_found_ok(const Registry& registry) {
  auto it = registry.find(1);
  if (it == registry.end()) {
    return 0;
  }
  if (registry.count(1) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

void unregister(Registry& registry) { registry.erase(1); }

int erased_in_callee_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  unregister(registry);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

void empty_registry(Registry& registry) { registry.clear(); }

int cleared_in_callee_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  empty_registry(registry);
  registry[2] = std::make_shared<Service>();
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

void unregister_other(std::map<int, std::shared_ptr<Service>>& registry) {
  registry.erase(2);
}

int ordered_erased_other_in_callee_ok() {
  std::map<int, std::shared_ptr<Service>> registry;
  registry[1] = std::make_shared<Service>();
  unregister_other(registry);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

void erase_one(std::unordered_map<int, int>& m) { m.erase(1); }

int erased_in_callee_reference_bad() {
  std::unordered_map<int, int> m;
  m[1] = 11;
  int& r = m[1];
  erase_one(m);
  return r;
}

void register_two(Registry& registry) {
  registry.emplace(2, std::make_shared<Service>());
}

int emplaced_in_callee_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  register_two(registry);
  if (registry.find(2) != registry.end()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

void register_any(Registry& registry, int key) {
  registry.emplace(key, std::make_shared<Service>());
}

int emplaced_symbolic_in_callee_bad(int key) {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  register_any(registry, key);
  if (registry.count(2) != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

void unregister_first(Registry& registry) {
  if (!registry.empty()) {
    registry.erase(registry.begin());
  }
}

int erased_element_in_callee_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  unregister_first(registry);
  if (registry.find(1) == registry.end()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int count_after_insert_with_older_lookup_bad(std::map<int, int>& m) {
  auto before = m.find(1);
  m.emplace(1, 7);
  if (m.count(1) == 1 && before == m.end()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int find_after_insert_with_older_lookup_bad(std::map<int, int>& m) {
  auto before = m.find(1);
  m.emplace(1, 7);
  if (m.find(1) != m.end() && before == m.end()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int at_assignment_seen_by_iterator_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  auto it = registry.find(1);
  if (it == registry.end()) {
    return 0;
  }
  registry.at(1) = nullptr;
  if (it->second == nullptr) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

void mutate(Registry&);

int unknown_mutation_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  mutate(registry);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int assigned_from_other_bad(const Registry& other) {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  registry = other;
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int moved_from_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  Registry taken = std::move(registry);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run() + static_cast<int>(taken.size());
}

int clear_then_find_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  registry.clear();
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

#if __cplusplus >= 201703L
int insert_or_assign_null_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  registry.insert_or_assign(1, nullptr);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int insert_or_assign_seen_by_iterator_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  auto it = registry.find(1);
  if (it == registry.end()) {
    return 0;
  }
  registry.insert_or_assign(1, nullptr);
  if (it->second == nullptr) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int insert_or_assign_seen_by_reference_bad() {
  int value = 7;
  std::unordered_map<int, int*> m;
  m[1] = &value;
  int*& ref = m[1];
  m.insert_or_assign(1, nullptr);
  return *ref;
}

void assign_two(Registry& registry) {
  registry.insert_or_assign(2, std::make_shared<Service>());
}

int insert_or_assign_in_callee_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  assign_two(registry);
  if (registry.count(2) != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int insert_or_assign_other_key_ok() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  registry.insert_or_assign(2, nullptr);
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}
#endif

struct ConstantHash {
  size_t operator()(int) const { return 0; }
};

// A user-defined hash is not assumed to be consistent with the equality.
int FP_registered_custom_hash_ok() {
  std::unordered_map<int, std::shared_ptr<Service>, ConstantHash> registry;
  registry[1] = std::make_shared<Service>();
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int moved_out_value_bad() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  std::shared_ptr<Service> taken = std::move(registry[1]);
  return registry[1]->run() + taken->run();
}

int stored_scalar_ok() {
  std::unordered_map<int, int> m;
  m[1] = 0;
  if (m.find(1)->second != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int stored_scalar_bad() {
  std::unordered_map<int, int> m;
  m[1] = 0;
  if (m.find(1)->second == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

Service* lookup(const Registry& registry, int key) {
  auto it = registry.find(key);
  return it == registry.end() ? nullptr : it->second.get();
}

// The key is symbolic in the callee, whose summary keeps the miss.
int FP_registered_lookup_in_callee_ok() {
  Registry registry;
  registry[1] = std::make_shared<Service>();
  return lookup(registry, 1)->run();
}

int emplaced_registration_ok() {
  Registry registry;
  registry.emplace(1, std::make_shared<Service>());
  auto it = registry.find(1);
  Service* service = it == registry.end() ? nullptr : it->second.get();
  return service->run();
}

int erased_reference_bad() {
  std::unordered_map<int, int> m;
  m[1] = 11;
  m[2] = 22;
  int& r = m[1];
  m.erase(1);
  return r;
}

int other_erase_ok() {
  std::unordered_map<int, int> m;
  m[1] = 11;
  m[2] = 22;
  int& r = m[1];
  m.erase(2);
  return r;
}

} // namespace unordered_map_keys
