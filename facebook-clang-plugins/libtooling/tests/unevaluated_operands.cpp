/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
namespace std {
class type_info;
}

struct Polymorphic {
  virtual ~Polymorphic() {}
};

struct Plain {};

int opaque();

int builtins(int n) {
  return __builtin_constant_p(1) + __builtin_constant_p(opaque()) +
         __builtin_constant_p(n) + __builtin_classify_type(n);
}

void typeids(Polymorphic& polymorphic, Plain& plain) {
  (void)typeid(polymorphic);
  (void)typeid(plain);
  (void)typeid(int);
}

template <class T>
void dependent_typeid(T& object) {
  (void)typeid(object);
}
