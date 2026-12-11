/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <list>
#include <memory>

extern "C" int open(const char*, int, ...);
extern "C" int close(int);

namespace shared_ptr_count_escape {

struct Client {
  const int fd;
  explicit Client(int f) : fd(f) {}
};

struct Server {
  std::list<std::shared_ptr<Client>> clients;

  // the list stores a copy of the owner, so the client and its descriptor outlive this call
  void keep_client_in_list_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    auto client = std::make_shared<Client>(fd);
    clients.push_back(client);
  }
};

// nothing else owns the client: the descriptor is lost with the last owner
void drop_only_owner_bad(const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  auto client = std::make_shared<Client>(fd);
}

// the list is local and dies with the function: the client is freed, its descriptor never closed
void local_list_then_drop_bad(const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  std::list<std::shared_ptr<Client>> clients;
  auto client = std::make_shared<Client>(fd);
  clients.push_back(client);
}

void log_client(const std::shared_ptr<Client>& client);

// a callee that is not known to store its argument may only read it: the descriptor still leaks
void read_only_callee_then_drop_bad(const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  auto client = std::make_shared<Client>(fd);
  log_client(client);
}

// a user-defined container is not known to store what it is given: the descriptor still leaks
struct ClientList {
  void push_back(const std::shared_ptr<Client>& client);
};

void user_container_push_back_then_drop_bad(ClientList& clients, const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  auto client = std::make_shared<Client>(fd);
  clients.push_back(client);
}

} // namespace shared_ptr_count_escape

namespace mylib {
// named like the standard container, but not it
template <class T>
struct list {
  void push_back(const T& value);
};
} // namespace mylib

namespace shared_ptr_count_escape {

void user_list_named_like_std_then_drop_bad(mylib::list<std::shared_ptr<Client>>& clients,
                                            const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  auto client = std::make_shared<Client>(fd);
  clients.push_back(client);
}

} // namespace shared_ptr_count_escape
