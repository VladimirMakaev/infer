/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <utility>
#include <vector>

extern "C" int open(const char*, int, ...);

namespace vector_push_back_owner {

// trivially copyable owners: copying one into a vector copies the descriptor or the pointer
struct Client {
  int fd;
  ~Client() = default;
};

struct PlainClient {
  int fd;
};

struct Buffer {
  char* p;
};

struct Server {
  std::vector<Client> clients;
  std::vector<PlainClient> plain_clients;

  void push_back_local_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    Client c{fd};
    clients.push_back(c);
  }

  void push_back_temporary_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    clients.push_back(Client{fd});
  }

  void insert_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    clients.insert(clients.end(), Client{fd});
  }

  void push_back_implicit_destructor_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    PlainClient c{fd};
    plain_clients.push_back(c);
  }

  // the descriptor is never stored
  void drop_client_bad(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    Client c{fd};
  }
};

// the vector is local and dies with the function: the descriptor is never closed
void local_vector_then_drop_bad(const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  std::vector<Client> clients;
  Client c{fd};
  clients.push_back(c);
}

std::vector<Buffer> buffers;

void push_back_malloc_into_global_ok() {
  Buffer b{(char*)malloc(16)};
  if (b.p == nullptr) {
    return;
  }
  buffers.push_back(b);
}

// pushed by a helper that receives the object by reference, before any of its fields is read

struct HelperServer {
  std::vector<Client> clients;

  void add(const Client& c) { clients.push_back(c); }

  void accept_via_member_helper_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    Client c{fd};
    add(c);
  }
};

void store(std::vector<Client>& v, const Client& c) { v.push_back(c); }

void accept_via_helper_ok(std::vector<Client>& v, const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  Client c{fd};
  store(v, c);
}

void store_moved(std::vector<Client>& v, Client&& c) { v.push_back(std::move(c)); }

void accept_via_rvalue_helper_ok(std::vector<Client>& v, const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  store_moved(v, Client{fd});
}

void store_buffer(std::vector<Buffer>& v, const Buffer& b) { v.push_back(b); }

void malloc_via_helper_ok(std::vector<Buffer>& v) {
  Buffer b{(char*)malloc(16)};
  if (b.p == nullptr) {
    return;
  }
  store_buffer(v, b);
}

void emplace_buffer(std::vector<Buffer>& v, const Buffer& b) { v.emplace_back(b); }

void malloc_via_emplace_helper_ok(std::vector<Buffer>& v) {
  Buffer b{(char*)malloc(16)};
  if (b.p == nullptr) {
    return;
  }
  emplace_buffer(v, b);
}

// the vector is local and dies with the function: the descriptor is never closed
void local_vector_via_helper_bad(const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  std::vector<Client> clients;
  Client c{fd};
  store(clients, c);
}

// the owner is nested deeper than the fields copied into the element

struct D9 {
  int fd;
};
struct D8 {
  D9 d;
};
struct D7 {
  D8 d;
};
struct D6 {
  D7 d;
};
struct D5 {
  D6 d;
};
struct D4 {
  D5 d;
};
struct D3 {
  D4 d;
};
struct D2 {
  D3 d;
};
struct D1 {
  D2 d;
};

void deep_owner_ok(std::vector<D1>& v, const char* path) {
  int fd = open(path, 0);
  if (fd < 0) {
    return;
  }
  D1 c;
  c.d.d.d.d.d.d.d.d.fd = fd;
  v.push_back(c);
}

} // namespace vector_push_back_owner
