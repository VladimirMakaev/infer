/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>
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

// not trivially copyable, yet a copy shares the descriptor or the pointer with the argument
struct ConnWithQueue {
  int fd;
  std::vector<int> pending;
};

struct ConnCopy {
  int fd;
  explicit ConnCopy(int f) : fd(f) {}
  ConnCopy(const ConnCopy& other) : fd(other.fd) {}
};

struct BufferCopy {
  char* p;
  explicit BufferCopy(char* q) : p(q) {}
  BufferCopy(const BufferCopy& other) : p(other.p) {}
};

struct BuffersWithQueue {
  char* p[2];
  std::vector<int> pending;
};

struct Level4 {
  int fd;
};
struct Level3 {
  Level4 inner;
};
struct Level2 {
  Level3 inner;
};
struct Level1 {
  Level2 inner;
};
// the descriptor is four members down
struct DeepConn {
  Level1 inner;
  std::vector<int> pending;
};

struct SharedOwners {
  std::vector<ConnWithQueue> conns;
  std::vector<ConnCopy> copies;
  std::vector<BufferCopy> buffers;
  std::vector<std::pair<int, int>> fd_pairs;
  std::vector<std::pair<int, char*>> ptr_pairs;
  std::vector<std::pair<std::string, char*>> named_ptrs;
  std::vector<BuffersWithQueue> buffer_arrays;
  std::vector<DeepConn> deep_conns;

  // helpers that store what they are given: the fields come from the caller
  void add(const ConnWithQueue& c) { conns.push_back(c); }
  void add_moved(ConnWithQueue&& c) { conns.push_back(std::move(c)); }
  // modifies its own copy, so taking it by value is needed
  void add_by_value(ConnWithQueue c) {
    c.pending.clear();
    conns.push_back(c);
  }
  void add_pair(const std::pair<int, char*>& p) { ptr_pairs.push_back(p); }
  void insert_at_end(const ConnWithQueue& c) { conns.insert(conns.end(), c); }
  void emplace_at_end(const ConnWithQueue& c) { conns.emplace(conns.end(), c); }

  void push_back_through_helper_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    add(c);
  }

  void push_back_moved_through_helper_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    add_moved(std::move(c));
  }

  // the descriptor is owned by the vector (no leak), but c could be moved into the call
  void push_back_by_value_through_helper_copy_bad(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    add_by_value(c);
  }

  void push_back_pair_through_helper_ok() {
    char* q = (char*)malloc(16);
    if (q == nullptr) {
      return;
    }
    std::pair<int, char*> p(1, q);
    add_pair(p);
  }

  void insert_through_helper_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    insert_at_end(c);
  }

  void emplace_through_helper_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    emplace_at_end(c);
  }

  void push_back_array_member_ok() {
    BuffersWithQueue b{};
    b.p[0] = (char*)malloc(16);
    if (b.p[0] == nullptr) {
      return;
    }
    buffer_arrays.push_back(b);
  }

  void push_back_deep_member_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    DeepConn c{};
    c.inner.inner.inner.inner.fd = fd;
    deep_conns.push_back(c);
  }

  // the element is a copy taken at the push: what the argument gets afterwards is not stored
  void descriptor_after_push_bad(const char* path) {
    ConnWithQueue c{-1, {}};
    conns.push_back(c);
    c.fd = open(path, 0);
  }

  void pointer_after_push_bad() {
    std::pair<int, char*> p(1, nullptr);
    ptr_pairs.push_back(p);
    p.second = (char*)malloc(16);
  }

  void push_back_with_member_vector_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    conns.push_back(c);
  }

  void push_back_moved_with_member_vector_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    conns.push_back(std::move(c));
  }

  void insert_with_member_vector_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnWithQueue c{fd, {}};
    conns.insert(conns.end(), c);
  }

  void push_back_user_copy_constructor_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    ConnCopy c(fd);
    copies.push_back(c);
  }

  void push_back_user_copy_constructor_malloc_ok() {
    BufferCopy b((char*)malloc(16));
    if (b.p == nullptr) {
      return;
    }
    buffers.push_back(b);
  }

  void push_back_pair_of_ints_ok(const char* path) {
    int fd = open(path, 0);
    if (fd < 0) {
      return;
    }
    std::pair<int, int> p(fd, 0);
    fd_pairs.push_back(p);
  }

  void push_back_pair_with_pointer_ok() {
    char* q = (char*)malloc(16);
    if (q == nullptr) {
      return;
    }
    std::pair<int, char*> p(1, q);
    ptr_pairs.push_back(p);
  }

  void push_back_pair_with_string_and_pointer_ok() {
    char* q = (char*)malloc(16);
    if (q == nullptr) {
      return;
    }
    std::pair<std::string, char*> p("k", q);
    named_ptrs.push_back(p);
  }
};

// the pushed object is an element of the vector itself: what it holds is read
// before the vector reallocates
void push_back_own_element_ok(std::vector<ConnWithQueue>& v) {
  if (!v.empty()) {
    v.push_back(v.back());
  }
}

void push_back_own_first_element_ok(std::vector<ConnWithQueue>& v) {
  v.push_back(v[0]);
}

void insert_own_element_ok(std::vector<ConnWithQueue>& v) {
  if (!v.empty()) {
    v.insert(v.begin(), v.back());
  }
}

void emplace_own_element_ok(std::vector<ConnWithQueue>& v) {
  if (!v.empty()) {
    v.emplace(v.begin(), v.back());
  }
}

void local_push_back_own_element_ok() {
  std::vector<ConnWithQueue> v;
  ConnWithQueue c{3, {}};
  v.push_back(c);
  v.push_back(v.back());
}

void push_back_own_pair_element_ok(std::vector<std::pair<int, char*>>& v) {
  if (!v.empty()) {
    v.push_back(v.back());
  }
}

// copying a partially initialized object is not a read of its fields
struct PartialConn {
  int fd;
  int flags;
  std::vector<int> pending;
};

void add_partial(std::vector<PartialConn>& out, const PartialConn& c) {
  out.push_back(c);
}

void push_back_partial_through_helper_ok(std::vector<PartialConn>& out) {
  PartialConn c;
  c.fd = 1;
  add_partial(out, c);
}

struct Node {
  int id;
  int unset;
  std::vector<int> children;
  void add_to(std::vector<Node>& all) const { all.push_back(*this); }
};

void push_back_partial_this_ok(std::vector<Node>& all) {
  Node n;
  n.id = 1;
  n.add_to(all);
}

struct SelfRegistered {
  int fd;
  int late;
  std::vector<int> pending;
  explicit SelfRegistered(std::vector<SelfRegistered>& all) : fd(-1) {
    all.push_back(*this);
    late = 0;
  }
};

void push_back_this_in_constructor_ok(std::vector<SelfRegistered>& all) {
  SelfRegistered s(all);
}

// the fields are not read, but the object is still accessed
void push_back_null_object_bad(std::vector<ConnWithQueue>& out) {
  ConnWithQueue* c = nullptr;
  out.push_back(*c);
}

// no body, takes the name by value
void use_name(std::string name);

// no body, takes the connection by value
void use_conn(ConnWithQueue conn);

// a class with copy constructors of its own, like a string
struct Record {
  std::vector<int> ids;
  std::string name;
};

// no body, takes the record by value
void use_record(Record record);

// no body, takes the pair by value
void use_named_pointer(std::pair<std::string, char*> p);

// The vector keeps the element, not the argument, so the argument can be moved into the call. The
// element shares at most the descriptor of a connection with it.
struct Registry {
  std::vector<std::string> names;
  std::vector<Record> records;
  std::vector<ConnWithQueue> conns;
  std::vector<std::pair<std::string, char*>> named_ptrs;

  // the descriptor is read before the push, so the element shares it
  void push_back_read_conn_then_pass_by_value_bad(ConnWithQueue conn) {
    if (conn.fd < 0) {
      return;
    }
    conns.push_back(conn);
    use_conn(conn);
  }

  void push_back_named_pointer_then_pass_by_value_bad(std::pair<std::string, char*> p) {
    if (p.second == nullptr) {
      return;
    }
    named_ptrs.push_back(p);
    use_named_pointer(p);
  }

  void emplace_then_pass_by_value_bad(std::string name) {
    names.emplace(names.end(), name);
    use_name(name);
  }

  void push_back_then_pass_by_value_bad(std::string name) {
    names.push_back(name);
    use_name(name);
  }

  void insert_then_pass_by_value_bad(std::string name) {
    names.insert(names.end(), name);
    use_name(name);
  }

  void push_back_record_then_pass_by_value_bad(Record record) {
    records.push_back(record);
    use_record(record);
  }

  void push_back_conn_then_pass_by_value_bad(ConnWithQueue conn) {
    conns.push_back(conn);
    use_conn(conn);
  }

  // the name is read after the call, so the copy into the call is needed; it is never modified,
  // though, so it could be taken by const reference
  size_t push_back_then_pass_and_read_const_refable_bad(std::string name) {
    names.push_back(name);
    use_name(name);
    return name.size();
  }

  // the argument is modified after the call, so the copy into the call is needed
  void push_back_then_pass_then_modify_ok(std::string name) {
    names.push_back(name);
    use_name(name);
    name.append("!");
  }

  void push_back_record_then_pass_then_modify_ok(Record record) {
    records.push_back(record);
    use_record(record);
    record.ids.push_back(1);
  }
};

} // namespace vector_push_back_owner
