/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <unordered_map>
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

// a copy that owns an object while storing null has not expired
int owning_null_copy_not_expired_ok(const S& p) {
  auto copy = p;
  if (copy.use_count() > 0 && !copy) {
    W weak(copy);
    if (weak.expired()) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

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

// A callee that releases another owner, or copies the block itself, does not see the copies of its
// caller: here the copy is then taken for one of two owners, so its destruction is not seen to
// destroy the object.
void reset_param(S& p) { p.reset(); }

int FN_last_copy_after_callee_reset_bad(S& p) {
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

int FN_empty_count_after_callee_copy_bad() {
  S empty;
  if (count_after_callee_copy(empty) == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

} // namespace shared_ptr_pending_copies
