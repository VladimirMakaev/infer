/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

namespace destroying_deallocation_effect {

// A destroying operator delete runs instead of the destructor: it is not run but approximated by
// an unknown effect on the object.

int* flag;

struct Alias {
  int* value;
  ~Alias() = default;
};

void cleanup(int* v) {
  Alias a{v};
  (void)a;
}

struct Deferred {
  int* value;
  ~Deferred() { cleanup(value); }
  static void operator delete(Deferred* p, std::destroying_delete_t) {
    p->~Deferred();
    *flag = 1;
    ::operator delete(p);
  }
};

int destroying_delete_effect_bad() {
  int guard = 0;
  flag = &guard;
  delete new Deferred{&guard};
  return guard ? *static_cast<int*>(nullptr) : 0;
}

} // namespace destroying_deallocation_effect
