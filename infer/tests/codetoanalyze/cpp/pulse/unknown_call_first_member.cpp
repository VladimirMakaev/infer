/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An object of a standard-layout class and its first non-static data member
// have the same address, so an unknown callee given the address of the first
// member can fill the whole object. A class that is not standard-layout gives
// no such guarantee.

namespace unknown_call_first_member {

struct Hdr {
  int Type;
};

struct State {
  Hdr Header;
  int Buttons;
};

// standard-layout, though neither trivially copyable nor trivial
struct WithDestructor {
  Hdr Header;
  int Buttons;
  ~WithDestructor();
};

// standard-layout: every field is declared in the base
struct FieldsInBase : State {};

// not standard-layout: fields are declared in the class and in its base
struct FieldsInBoth : State {
  int Extra;
};

// not standard-layout: the fields have different access control
class MixedAccess {
 public:
  Hdr Header;
  int Buttons;
  int get_hidden() { return hidden; }

 private:
  int hidden;
};

// not standard-layout: polymorphic
struct Polymorphic {
  Hdr Header;
  int Buttons;
  virtual ~Polymorphic();
};

struct SelfFilling {
  int Type;
  void fill();
};

struct WithSelfFilling {
  SelfFilling Header;
  int Buttons;
};

int get_hdr(Hdr* h);
int get_hdr_ref(Hdr& h);
int get_hdr_const_ref(const Hdr& h);

int first_member_uninit_ok() {
  State s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int first_member_ref_uninit_ok() {
  State s;
  if (get_hdr_ref(s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int with_destructor_first_member_uninit_ok() {
  WithDestructor s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int fields_in_base_first_member_uninit_ok() {
  FieldsInBase s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int fields_in_both_first_member_uninit_bad() {
  FieldsInBoth s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int mixed_access_first_member_uninit_bad() {
  MixedAccess s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int polymorphic_first_member_uninit_bad() {
  Polymorphic s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int const_ref_first_member_uninit_bad() {
  State s;
  if (get_hdr_const_ref(s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

// the receiver of a method is an object of the member's own class
int method_on_first_member_uninit_bad() {
  WithSelfFilling s;
  s.Header.fill();
  return s.Buttons;
}

// a const object can only change in its mutable members
struct ImmutableSibling {
  mutable Hdr Header;
  int* value;
};

int mutable_head_of_const_object_bad() {
  const ImmutableSibling s = {{0}, nullptr};
  get_hdr(&s.Header);
  return *s.value;
}

int mutable_head_of_const_object_callback_bad(void (*callback)(Hdr*)) {
  const ImmutableSibling s = {{0}, nullptr};
  callback(&s.Header);
  return *s.value;
}

} // namespace unknown_call_first_member
