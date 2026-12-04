/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <atomic>

// Known false positive. The integer-atomic models also match the implicit conversion
// `operator T()` of a std::atomic whose T is a struct. For such a T the value is returned
// through a hidden return-value pointer, which the model takes for the optional memory-order
// argument: it never writes the returned struct, so the caller's temporary stays uninitialized.
// Inside one procedure this is hidden; through an accessor that returns the atomic member by
// conversion, a read of a field of the result is reported although the atomic was initialized.
// The FP_ rows disappear when the models leave a struct-returning conversion alone; the explicit
// load() accessor is silent today, and the _bad control reads a field that is really uninitialized.

namespace uninit_atomic_struct_conversion {

struct Client {
  int uid;
  int pid;
};

class Connection {
 public:
  Connection() : focus_({0, 0}) {}
  virtual ~Connection() = default;
  virtual const Client virtual_by_conversion() const { return focus_; }
  const Client by_conversion() const { return focus_; }
  const Client by_load() const { return focus_.load(); }
  std::atomic<Client> focus_;
};

int FP_field_of_virtual_conversion_ok(const Connection& c) {
  return c.virtual_by_conversion().pid;
}

int FP_field_of_conversion_ok(const Connection& c) { return c.by_conversion().pid; }

int field_of_load_ok(const Connection& c) { return c.by_load().pid; }

int field_really_uninitialized_bad() {
  Client c;
  c.uid = 0;
  return c.pid;
}

} // namespace uninit_atomic_struct_conversion
