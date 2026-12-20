/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// typeid with a std::type_info laid out as libstdc++'s, whose member is __name: the translation
// must not name a member of the library's type_info (libc++ calls it __type_name). The builtin
// returns the address of the type_info object and reads no field of it.
namespace std {
class type_info {
 public:
  virtual ~type_info();
  const char* name() const { return __name; }
  bool operator==(const type_info& arg) const { return __name == arg.__name; }

 protected:
  const char* __name;
};
} // namespace std

struct Polymorphic {
  virtual ~Polymorphic() {}
  int f;
};

struct NonPolymorphic {
  int f;
};

// evaluated at run time: the operand is an argument of the builtin, followed by 0 as typeid does
// not test its address for null
const char* typeid_polymorphic_operand(Polymorphic& p) { return typeid(p).name(); }

// a non-polymorphic operand is not evaluated, clang still gives it
const char* typeid_non_polymorphic_operand(NonPolymorphic& p) {
  return typeid(p).name();
}

bool typeid_type_operand(Polymorphic& p) { return typeid(p) == typeid(NonPolymorphic); }

const std::type_info& typeid_bound_to_reference() { return typeid(int); }
