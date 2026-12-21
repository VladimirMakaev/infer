/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An object of a standard-layout class and its first non-static data member
// have the same address, so an unknown callee given the address of the first
// member, a header the caller wrote into, can fill the whole object. A class
// that is not standard-layout gives no such guarantee, and a header nobody
// wrote into may be all that the callee writes.

namespace unknown_call_first_member {

struct Hdr {
  int Type;
  double Time;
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
  double Time;
  void fill();
};

struct WithSelfFilling {
  SelfFilling Header;
  int Buttons;
};

// the constructor writes the header and leaves [Buttons] uninitialized
struct PreparedHeader {
  mutable Hdr Header;
  int Buttons;
  PreparedHeader() { Header.Type = 1; }
};

struct ImmutableSibling {
  mutable Hdr Header;
  int* value;
};

struct PointingSibling {
  mutable Hdr Header;
  const int* value;
};

int get_hdr(Hdr* h);
int get_hdr_ref(Hdr& h);
int get_hdr_const_ref(const Hdr& h);

int tag_stored_header_uninit_ok() {
  State s;
  s.Header.Type = 1;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int copied_header_uninit_ok(const Hdr& h) {
  State s;
  s.Header = h;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int tag_stored_header_ref_uninit_ok() {
  State s;
  s.Header.Type = 1;
  if (get_hdr_ref(s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int with_destructor_first_member_uninit_ok() {
  WithDestructor s;
  s.Header.Type = 1;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int fields_in_base_first_member_uninit_ok() {
  FieldsInBase s;
  s.Header.Type = 1;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int constructor_prepared_header_uninit_ok() {
  PreparedHeader s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

// nothing was written into the header: the callee may write only the member
int unwritten_header_uninit_bad() {
  State s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int fields_in_both_first_member_uninit_bad() {
  FieldsInBoth s;
  s.Header.Type = 1;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int mixed_access_first_member_uninit_bad() {
  MixedAccess s;
  s.Header.Type = 1;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int polymorphic_first_member_uninit_bad() {
  Polymorphic s;
  s.Header.Type = 1;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int const_ref_first_member_uninit_bad() {
  State s;
  s.Header.Type = 1;
  if (get_hdr_const_ref(s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

// the receiver of a method is an object of the member's own class
int method_on_first_member_uninit_bad() {
  WithSelfFilling s;
  s.Header.Type = 1;
  s.Header.fill();
  return s.Buttons;
}

// a const object can only change in its mutable members
int mutable_head_of_const_object_bad() {
  const ImmutableSibling s = {{1, 0.0}, nullptr};
  get_hdr(&s.Header);
  return *s.value;
}

int mutable_head_of_const_object_callback_bad(void (*callback)(Hdr*)) {
  const ImmutableSibling s = {{1, 0.0}, nullptr};
  callback(&s.Header);
  return *s.value;
}

int mutable_head_of_const_object_uninit_bad() {
  const PreparedHeader s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int mutable_head_of_const_object_uninit_callback_bad(int (*callback)(Hdr*)) {
  const PreparedHeader s;
  if (callback(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

// the callee may fill the object, not what its pointers point to
int header_of_object_pointing_to_uninit_bad(int (*callback)(Hdr*)) {
  int uninit;
  PointingSibling s = {{1, 0.0}, &uninit};
  if (callback(&s.Header) < 0) {
    return 0;
  }
  return *s.value;
}

} // namespace unknown_call_first_member
