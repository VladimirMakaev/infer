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

// copied and moved by user-provided constructors that share the pointer, so the element owns it
struct Handle {
  int* p;
  explicit Handle(int* p) : p(p) {}
  Handle(const Handle& h) : p(h.p) {}
  Handle(Handle&& h) : p(h.p) {}
  Handle& operator=(const Handle&) = default;
  Handle& operator=(Handle&&) = default;
};

void push_back_shared_by_constructor_ok(std::vector<Handle>& out) {
  Handle h(new int(1));
  out.push_back(h);
}

void insert_shared_by_constructor_ok(std::vector<Handle>& out) {
  Handle h(new int(1));
  out.insert(out.begin(), h);
}

void insert_count_shared_by_constructor_ok(std::vector<Handle>& out) {
  Handle h(new int(1));
  out.insert(out.end(), 1, h);
}

void emplace_shared_by_constructor_ok(std::vector<Handle>& out) {
  Handle h(new int(1));
  out.emplace(out.begin(), h);
}

void push_back_moved_handle_ok(std::vector<Handle>& out) {
  Handle h(new int(1));
  out.push_back(std::move(h));
}

void push_back_temporary_handle_ok(std::vector<Handle>& out) {
  out.push_back(Handle(new int(1)));
}

void handle_never_stored_bad() { Handle h(new int(1)); }

} // namespace vector_push_back_owner
