/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <unordered_map>
#include <utility>
#include <vector>

namespace shared_ptr_pending_copies {

struct Item {
  int v;
};

using S = std::shared_ptr<Item>;
using W = std::weak_ptr<Item>;

// Copying a shared_ptr whose control block is not tracked, e.g. a map value, does not test its
// pointer: nothing says that the copied value is null. This was reported before.
struct Registry {
  std::unordered_map<int, S> items_;
  void shutdown_all(int flag) {
    for (const auto& it : items_) {
      auto item = it.second;
      if (item->v == flag) {
        item->v = !flag;
      }
    }
  }
};

struct Client {
  Registry registry_;
  void shutdown() { registry_.shutdown_all(0); }
};

struct Clients {
  std::vector<std::shared_ptr<Client>> clients_;
  std::vector<std::shared_ptr<Client>> remove_all() {
    std::vector<std::shared_ptr<Client>> out;
    out.swap(clients_);
    return out;
  }
};

void shutdown_removed_clients_ok(Clients& clients) {
  for (auto& client : clients.remove_all()) {
    client->shutdown();
  }
}

void shutdown_removed_client_with_item_ok() {
  auto client = std::make_shared<Client>();
  client->registry_.items_.emplace(0, std::make_shared<Item>());
  Clients clients;
  clients.clients_.push_back(client);
  shutdown_removed_clients_ok(clients);
}

// The value stored in the map is not followed to the loop over the map, so an explicit null is not
// seen either.
void FN_shutdown_removed_client_with_null_item_bad() {
  auto client = std::make_shared<Client>();
  client->registry_.items_.emplace(0, nullptr);
  Clients clients;
  clients.clients_.push_back(client);
  shutdown_removed_clients_ok(clients);
}

std::vector<S> make_items();

// the element still owns its object after its copy is destroyed
int element_after_copy_scope_ok() {
  int total = 0;
  for (auto& item : make_items()) {
    {
      auto copy = item;
      total += copy->v;
    }
    total += item->v;
  }
  return total;
}

// A copy of an argument is as null and as empty as the argument.
int read_copy(const S& p) {
  auto copy = p;
  return copy->v;
}

int read_copy_of_empty_bad() {
  S empty;
  return read_copy(empty);
}

int read_copy_of_nullptr_bad() { return read_copy(nullptr); }

int read_copy_of_object_ok() { return read_copy(std::make_shared<Item>()); }

// owns a control block but stores null
int owning_null_alias_bad() {
  S p(static_cast<Item*>(nullptr));
  return read_copy(p);
}

int use_count_of_copy(const S& p) {
  auto copy = p;
  return static_cast<int>(copy.use_count());
}

int copy_of_empty_has_no_owner_bad() {
  S empty;
  if (use_count_of_copy(empty) == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int copy_of_owner_is_not_unique_ok() {
  if (use_count_of_copy(std::make_shared<Item>()) == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// A copy is an owner: releasing the source does not destroy the object, and destroying the copy of
// an empty pointer destroys nothing.
int use_copy_after_source_reset(S& p) {
  S copy = p;
  p.reset();
  return copy ? copy->v : 0;
}

int use_copy_after_source_reset_ok() {
  auto p = std::make_shared<Item>();
  return use_copy_after_source_reset(p);
}

void drop_copy(const S& p) { S copy = p; }

int empty_alias_copy_dropped_ok() {
  auto owner = std::make_shared<Item>();
  S alias(S(), owner.get());
  drop_copy(alias);
  return owner->v;
}

struct Holder {
  S member_;
  void clear() { member_.reset(); }
  int keep_alive_then_clear_ok() {
    S keep = member_;
    clear();
    return keep->v;
  }
};

// copies of pointers known not to be null add no case to tell apart
int null_after_five_copies_bad(const S& a,
                               const S& b,
                               const S& c,
                               const S& d,
                               const S& e,
                               bool flag) {
  if (!a || !b || !c || !d || !e) {
    return 7;
  }
  int good = 42;
  int* raw;
  if (flag) {
    raw = &good;
  } else {
    raw = nullptr;
  }
  S a1(a);
  S b1(b);
  S c1(c);
  S d1(d);
  S e1(e);
  int r = *raw;
  return r ^ a1->v ^ b1->v ^ c1->v ^ d1->v ^ e1->v;
}

// The count of a copy is exact, also for callees: one that releases another owner, copies the same
// pointer or only reads the count sees what the caller's copy did.
void reset_param(S& p) { p.reset(); }

int last_copy_after_callee_reset_bad(S& p) {
  S keep = p;
  Item* raw = keep.get();
  reset_param(p);
  keep.reset();
  return raw->v;
}

int read_checked_copy(const S& p) {
  auto copy = p;
  return copy ? copy->v : 0;
}

int count_after_callee_copy(const S& p) {
  S keep = p;
  read_checked_copy(p);
  return static_cast<int>(keep.use_count());
}

int empty_count_after_callee_copy_bad() {
  S empty;
  if (count_after_callee_copy(empty) == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

long count_in_callee(const S& p) { return p.use_count(); }

int callee_sees_copy_bad(const S& p) {
  long start = p.use_count();
  if (!p || start <= 0) {
    return 0;
  }
  auto copy = p;
  if (count_in_callee(copy) == start + 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int callee_sees_copy_ok(const S& p) {
  long start = p.use_count();
  if (!p || start <= 0) {
    return 0;
  }
  auto copy = p;
  if (count_in_callee(copy) != start + 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int callee_count_never_negative_ok(const S& p) {
  auto copy = p;
  if (count_in_callee(copy) < 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// An alias of a copy owns what the copy owns, whatever it stores.
int alias_of_owning_copy_bad(const S& p) {
  auto copy = p;
  S alias(copy, nullptr);
  if (alias.use_count() > 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int alias_of_empty_copy_ok() {
  S empty;
  auto copy = empty;
  S alias(copy, nullptr);
  if (alias.use_count() > 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// Weak pointers follow the ownership of the shared_ptr they are made from, not what it stores.
int empty_alias_weak_expired_ok(const S& p) {
  auto copy = p;
  if (copy && copy.use_count() == 0) {
    W weak(copy);
    if (!weak.expired()) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

int owning_null_alias_weak_alive_bad(const S& p) {
  auto copy = p;
  S alias(copy, nullptr);
  if (p.use_count() > 0) {
    W weak(alias);
    if (!weak.expired()) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

int owning_null_alias_weak_expired_ok(const S& p) {
  auto copy = p;
  S alias(copy, nullptr);
  if (p.use_count() > 0) {
    W weak(alias);
    if (weak.expired()) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

// reading the counts of copies adds no case to tell apart either
int null_after_five_observed_copies_bad(const S& a,
                                        const S& b,
                                        const S& c,
                                        const S& d,
                                        const S& e,
                                        bool flag) {
  if (!a || !b || !c || !d || !e) {
    return 7;
  }
  int good = 42;
  int* raw;
  if (flag) {
    raw = &good;
  } else {
    raw = nullptr;
  }
  auto a1 = a;
  auto b1 = b;
  auto c1 = c;
  auto d1 = d;
  auto e1 = e;
  (void)a1.use_count();
  (void)b1.use_count();
  (void)c1.use_count();
  (void)d1.use_count();
  (void)e1.use_count();
  int r = *raw;
  return r ^ a1->v ^ b1->v ^ c1->v ^ d1->v ^ e1->v;
}

// What a copy decided about its source only holds for the pointer it copied in the control block it
// shares: replacing either one forgets it.
int null_owner_swapped_into_copy_bad(const S& p) {
  auto copy = p;
  if (copy.use_count() <= 0) {
    return 0;
  }
  S null_owner(static_cast<Item*>(nullptr));
  copy.swap(null_owner);
  if (copy == nullptr) {
    return copy->v;
  }
  return 0;
}

int null_owner_moved_into_copy_bad(const S& p) {
  auto copy = p;
  if (copy.use_count() <= 0) {
    return 0;
  }
  S null_owner(static_cast<Item*>(nullptr));
  copy = std::move(null_owner);
  if (!copy) {
    return copy->v;
  }
  return 0;
}

int null_owner_assigned_to_copy_bad(const S& p) {
  auto copy = p;
  if (copy.use_count() <= 0) {
    return 0;
  }
  S null_owner(static_cast<Item*>(nullptr));
  copy = null_owner;
  if (!copy) {
    return copy->v;
  }
  return 0;
}

int copy_reset_to_typed_null_bad(const S& p) {
  auto copy = p;
  if (copy.use_count() <= 0) {
    return 0;
  }
  copy.reset(static_cast<Item*>(nullptr));
  if (!copy) {
    return copy->v;
  }
  return 0;
}

int empty_alias_swapped_into_empty_copy_bad(const S& p) {
  auto copy = p;
  if (copy.use_count() != 0) {
    return 0;
  }
  Item live{42};
  S alias(S{}, &live);
  copy.swap(alias);
  if (copy) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int empty_alias_of_empty_copy_bad(const S& p) {
  auto copy = p;
  if (copy.use_count() != 0) {
    return 0;
  }
  Item live{42};
  S alias(copy, &live);
  if (alias) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int empty_swapped_into_owning_copy_ok(const S& p) {
  auto copy = p;
  if (copy.use_count() <= 0) {
    return 0;
  }
  S empty;
  copy.swap(empty);
  if (copy) {
    return copy->v;
  }
  return 0;
}

// a dereference shows that a copy is not empty: unrelated null values are still found after many
// copies
int null_after_five_dereferenced_copies_bad(const S& a,
                                            const S& b,
                                            const S& c,
                                            const S& d,
                                            const S& e,
                                            bool flag) {
  int good = 42;
  int* raw = flag ? &good : nullptr;
  int sum = 0;
  auto a1 = a;
  sum += a1->v;
  auto b1 = b;
  sum += b1->v;
  auto c1 = c;
  sum += c1->v;
  auto d1 = d;
  sum += d1->v;
  auto e1 = e;
  sum += e1->v;
  return sum + *raw;
}

} // namespace shared_ptr_pending_copies
