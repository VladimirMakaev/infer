/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <memory>
#include <string>
#include <utility>
#include <vector>

namespace vector_element_destructor {

struct Base {
  virtual ~Base() {}
  virtual int get() = 0;
};

struct Derived : Base {
  int get() override { return 1; }
};

// Owns its pointee through a member that the generated destructor destroys.
struct Owner {
  std::unique_ptr<Base> owned;
  explicit Owner(std::unique_ptr<Base> p) : owned(std::move(p)) {}
};

// Owners all the way down: destroying one deletes everything it reaches.
struct Nested {
  Owner owner;
  std::string name;
  int count;
  explicit Nested(std::unique_ptr<Base> p)
      : owner(std::move(p)), name("nested"), count(0) {}
};

// The element is built from a raw pointer by a constructor that is not
// modelled, so it is at no known index of the vector.
int local_vector_of_unique_ptr_ok() {
  std::vector<std::unique_ptr<Base>> v;
  v.emplace_back(new Derived);
  return static_cast<int>(v.size());
}

void cleared_vector_of_unique_ptr_ok() {
  std::vector<std::unique_ptr<Base>> v;
  v.emplace_back(new Derived);
  v.clear();
}

// The vector dies in the destructor of the object that holds it, where none
// of its elements are known: the caller is where they are.
struct OwnerHolder {
  std::vector<Owner> owners;
  void add(Owner&& owner) { owners.emplace_back(std::move(owner)); }
};

int vector_of_owners_in_holder_ok() {
  OwnerHolder h;
  h.add(Owner(std::unique_ptr<Base>(new Derived)));
  return static_cast<int>(h.owners.size());
}

struct PointerHolder {
  std::vector<std::unique_ptr<Base>> pointers;
  void add(Base* p) { pointers.emplace_back(p); }
};

int vector_of_unique_ptr_in_holder_ok() {
  PointerHolder h;
  h.add(new Derived);
  return static_cast<int>(h.pointers.size());
}

void delete_holder(PointerHolder* h) { delete h; }

void holder_deleted_by_callee_ok() {
  PointerHolder* h = new PointerHolder;
  h->add(new Derived);
  delete_holder(h);
}

struct NestedHolder {
  std::vector<Nested> nested;
  void add(std::unique_ptr<Base> p) { nested.emplace_back(std::move(p)); }
};

int vector_of_nested_owners_in_holder_ok() {
  NestedHolder h;
  h.add(std::unique_ptr<Base>(new Derived));
  return static_cast<int>(h.nested.size());
}

// Growing a vector moves its elements to new storage, and what they own goes
// with them. A helper that grows the vector does not know the reservation its
// caller made, so it replaces storage whose elements the caller put there.
struct Generators {
  std::vector<Owner> owners;
  void populate(Owner&& owner) { owners.emplace_back(std::move(owner)); }
  Generators(Owner&& first, Owner&& second) {
    owners.reserve(2);
    populate(std::move(first));
    populate(std::move(second));
  }
};

Generators generators_filled_by_helper_ok() {
  return Generators(Owner(std::unique_ptr<Base>(new Derived)),
                    Owner(std::unique_ptr<Base>(new Derived)));
}

int local_vector_grown_twice_ok() {
  std::vector<Owner> v;
  v.emplace_back(Owner(std::unique_ptr<Base>(new Derived)));
  v.emplace_back(Owner(std::unique_ptr<Base>(new Derived)));
  return static_cast<int>(v.size());
}

// TRUE POSITIVES: nothing deletes what these elements point at, so destroying
// the vector loses the only pointer to it.
struct RawOwner {
  Base* raw;
  explicit RawOwner(Base* p) : raw(p) {}
};

int local_vector_of_raw_owners_bad() {
  std::vector<RawOwner> v;
  v.emplace_back(new Derived);
  return static_cast<int>(v.size());
}

int raw_owners_vector_grown_twice_bad() {
  std::vector<RawOwner> v;
  v.emplace_back(new Derived);
  v.emplace_back(new Derived);
  return static_cast<int>(v.size());
}

struct RawOwnerHolder {
  std::vector<RawOwner> owners;
  void add(Base* p) { owners.emplace_back(p); }
};

int vector_of_raw_owners_in_holder_bad() {
  RawOwnerHolder h;
  h.add(new Derived);
  return static_cast<int>(h.owners.size());
}

struct RawPointerHolder {
  std::vector<Base*> pointers;
  void add(Base* p) { pointers.push_back(p); }
};

int vector_of_raw_pointers_in_holder_bad() {
  RawPointerHolder h;
  h.add(new Derived);
  return static_cast<int>(h.pointers.size());
}

// One raw member is enough: the generated destructor deletes what the other
// member owns, not what this one points at.
struct HalfOwner {
  std::unique_ptr<Base> owned;
  Base* raw;
  HalfOwner(Base* o, Base* r) : owned(o), raw(r) {}
};

struct HalfOwnerHolder {
  std::vector<HalfOwner> owners;
  void add(Base* o, Base* r) { owners.emplace_back(o, r); }
};

int vector_of_half_owners_in_holder_bad() {
  HalfOwnerHolder h;
  h.add(new Derived, new Derived);
  return static_cast<int>(h.owners.size());
}

// A pointer released from its element is no longer the element's to delete.
int pointer_released_from_element_bad() {
  std::vector<std::unique_ptr<Base>> v;
  v.push_back(std::unique_ptr<Base>(new Derived));
  Base* p = v[0].release();
  return p->get();
}

// The generated destructor does not close a descriptor kept in a member, even
// beside a member that owns memory.
struct Connection {
  int fd;
  std::unique_ptr<Base> handler;
  Connection(int f, Base* h) : fd(f), handler(h) {}
};

struct ConnectionHolder {
  std::vector<Connection> connections;
  void add(int fd, Base* h) { connections.emplace_back(fd, h); }
};

void vector_of_connections_in_holder_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd >= 0) {
    ConnectionHolder h;
    h.add(fd, new Derived);
  }
}

} // namespace vector_element_destructor
