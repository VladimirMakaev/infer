/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <typeinfo>

namespace typeid_force_continue {

struct Polymorphic {
  virtual ~Polymorphic() = default;
};

int always_throws() { throw 17; }

// The handler of std::bad_typeid receives the exception of a typeid of a null pointer.
int typeid_of_null_caught_bad() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    return *null_pointer;
  }
  return 0;
}

// The call throws an int before typeid is evaluated. The analysis goes on past the call without
// its summary, so it must not send that path to the handler.
int typeid_after_call_that_always_throws_ok() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)typeid(*(always_throws(), object));
  } catch (const std::bad_typeid&) {
    return *null_pointer;
  }
  return 0;
}

} // namespace typeid_force_continue
