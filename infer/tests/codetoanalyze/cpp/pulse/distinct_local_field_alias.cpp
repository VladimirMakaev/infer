/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <memory>
#include <vector>

// Summary application must not make the fields of two different local variables one cell. The
// implicit move assignment of a struct holding a shared_ptr has a self-assignment case, whose
// precondition is that the source and the destination are one object. Applied to a local and to
// the temporary it is assigned from, that case made their shared_ptr fields one cell, so the
// destructor of the temporary appeared to delete what the local still owns.

namespace distinct_local_field_alias {

struct Message {
  std::shared_ptr<const std::vector<uint8_t>> bytes;
  const int* root = nullptr;
  explicit operator bool() const { return root != nullptr; }
};

Message unknown_message(int channel);

int assigned_from_temporary_early_return_ok(int channel) {
  Message msg;
  { msg = unknown_message(channel); }
  if (!msg) {
    return 0;
  }
  return 1;
}

int assigned_from_temporary_reaches_end_ok(int channel) {
  Message msg;
  { msg = unknown_message(channel); }
  return msg ? 1 : 0;
}

int initialised_from_temporary_ok(int channel) {
  Message msg = unknown_message(channel);
  return msg ? 1 : 0;
}

struct Owner {
  int* p;
  ~Owner() { delete p; }
};

// the copy shares the pointer, not the cell: both destructors delete it
void copied_owner_deleted_twice_bad() {
  Owner a{new int(1)};
  Owner b{nullptr};
  b = a;
}

struct Holder {
  int* p;
};

void release(Holder& h) { delete h.p; }

int read(const Holder& h) { return *h.p; }

// the same local released then read: its field is one cell
int same_local_released_then_read_bad() {
  Holder h{new int(1)};
  release(h);
  return read(h);
}

// two locals holding one pointer: the values are equal, the cells are not
int two_locals_holding_one_pointer_bad() {
  int* p = new int(1);
  Holder h1{p};
  Holder h2{p};
  release(h1);
  return read(h2);
}

union Word {
  int as_int;
  float as_float;
};

static bool same_address(const void* p, const void* q) { return p == q; }

// the members of a union share their address, and they lie in the same local
int union_members_share_address_bad() {
  Word w;
  w.as_int = 0;
  if (same_address(&w.as_int, &w.as_float)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Count {
  int n;
};

static bool same_count(const Count& a, const Count& b) { return a.n == b.n; }

int count_from_one_source();
int count_from_another_source();

// the fields of two locals are different cells, but they can hold equal values
int equal_values_in_two_locals_bad() {
  Count a{count_from_one_source()};
  Count b{count_from_another_source()};
  if (same_count(a, b)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace distinct_local_field_alias
