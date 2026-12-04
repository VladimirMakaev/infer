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

namespace shared_ptr_copy_count {

struct Entry {
  bool server_;
  void close();
};

// Copying a shared_ptr does not test its pointer: nothing says that a copied value is null.
struct Registry {
  std::unordered_map<int, std::shared_ptr<Entry>> items_;
  void shutdown_all(bool server) {
    for (const auto& it : items_) {
      auto entry = it.second;
      if (entry->server_ == server) {
        entry->server_ = !server;
      }
    }
  }
};

struct Client {
  Registry registry_;
  void shutdown() { registry_.shutdown_all(false); }
};

struct Clients {
  std::vector<std::shared_ptr<Client>> clients_;
  std::vector<std::shared_ptr<Client>> remove_all() {
    std::vector<std::shared_ptr<Client>> out;
    out.swap(clients_);
    return out;
  }
};

void shutdown_removed_clients(Clients& clients) {
  for (auto& client : clients.remove_all()) {
    client->shutdown();
  }
}

std::shared_ptr<Client> client_with_entry() {
  auto client = std::make_shared<Client>();
  client->registry_.items_.emplace(0, std::make_shared<Entry>());
  return client;
}

void shutdown_removed_client_with_entry_ok() {
  Clients clients;
  clients.clients_.push_back(client_with_entry());
  shutdown_removed_clients(clients);
}

void shutdown_removed_client_without_entries_ok() {
  Clients clients;
  clients.clients_.push_back(std::make_shared<Client>());
  shutdown_removed_clients(clients);
}

// The value stored in the map is not followed to the loop over the map, so an explicit null is not
// seen either: before, the same report was given here as for the two cases above.
void FN_shutdown_removed_client_with_null_entry_bad() {
  auto client = std::make_shared<Client>();
  client->registry_.items_.emplace(0, nullptr);
  Clients clients;
  clients.clients_.push_back(client);
  shutdown_removed_clients(clients);
}

struct Server {
  std::unordered_map<unsigned, std::shared_ptr<Entry>> channels_;
  void shutdown() {
    std::vector<std::shared_ptr<Entry>> copy;
    for (const auto& it : channels_) {
      copy.push_back(it.second);
    }
    channels_.clear();
    for (auto& entry : copy) {
      entry->close();
    }
  }
};

void shutdown_twice_ok(Server& server) {
  server.shutdown();
  server.shutdown();
}

// A copy of a pointer that is known to be null is still null.
int copy_of_default_bad() {
  std::shared_ptr<Entry> empty;
  auto copy = empty;
  return copy->server_;
}

int copy_of_reset_bad(std::shared_ptr<Entry> p) {
  p.reset();
  auto copy = p;
  return copy->server_;
}

int read_copy(const std::shared_ptr<Entry>& p) {
  auto copy = p;
  return copy->server_;
}

int read_copy_of_empty_bad() {
  std::shared_ptr<Entry> empty;
  return read_copy(empty);
}

int read_copy_of_nullptr_bad() { return read_copy(nullptr); }

int read_copy_of_object_ok() { return read_copy(std::make_shared<Entry>()); }

// The count says whether a copy owns an object, not whether it points to one: a non-null pointer
// that shares an empty owner is copied with a count of zero.
int zero_count_alias_bad(Entry* entry) {
  std::shared_ptr<Entry> alias(std::shared_ptr<Entry>(), entry);
  auto copy = alias;
  if (copy.use_count() == 0) {
    int* p = nullptr;
    return *p;
  }
  copy.reset();
  return 0;
}

int zero_count_alias_ok(Entry* entry) {
  std::shared_ptr<Entry> alias(std::shared_ptr<Entry>(), entry);
  auto copy = alias;
  if (copy.use_count() != 0) {
    int* p = nullptr;
    return *p;
  }
  copy.reset();
  return 0;
}

// A copy that shares ownership of an object while storing null still owns it: a weak pointer
// made from it has not expired, and locking it shares that ownership.
int owning_null_copy_not_expired_ok(const std::shared_ptr<Entry>& p) {
  auto copy = p;
  if (copy.use_count() > 0 && !copy) {
    std::weak_ptr<Entry> weak(copy);
    if (weak.expired()) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

int owning_null_copy_locks_ok(const std::shared_ptr<Entry>& p) {
  auto copy = p;
  if (copy.use_count() > 0 && !copy) {
    std::weak_ptr<Entry> weak(copy);
    if (weak.lock().use_count() == 0) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

// Locking it gives an owner that stores null, which is reported when dereferenced (latent: it
// depends on the copied pointer).
int locked_owning_null_copy_bad(const std::shared_ptr<Entry>& p) {
  auto copy = p;
  if (copy.use_count() > 0 && !copy) {
    std::weak_ptr<Entry> weak(copy);
    auto locked = weak.lock();
    if (locked.use_count() > 0) {
      return locked->server_;
    }
  }
  return 0;
}

} // namespace shared_ptr_copy_count
