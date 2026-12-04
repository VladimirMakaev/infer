/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Two pointers to member functions naming the same member function can still
// differ, by the adjustment of the receiver or by virtual dispatch, so their
// comparison must not be decided from the member function alone.
namespace member_function_pointer {

struct Callback {
  int a() { return 1; }
  int b() { return 2; }
};

using Member = int (Callback::*)();

int distinct_member_targets_Bad() {
  Member pm = &Callback::a;
  if (pm == &Callback::b) {
    return 0;
  }
  int array[1] = {0};
  int i = 1;
  return array[i];
}

int distinct_member_targets_Good() {
  Member pm = &Callback::a;
  if (pm != &Callback::b) {
    return 0;
  }
  int array[1] = {0};
  return array[0];
}

struct Root {
  int state;
  int run() { return state; }
  virtual int virtual_run() { return state; }
};
struct Left : Root {};
struct Right : Root {};
struct Diamond : Left, Right {};

using DiamondMember = int (Diamond::*)();

// [left] and [right] call [Root::run] on the two different [Root] subobjects
int copied_receiver_adjustments_Bad(Diamond& receiver) {
  DiamondMember left = static_cast<int (Left::*)()>(&Root::run);
  DiamondMember right = static_cast<int (Right::*)()>(&Root::run);
  if (left == right) {
    return 0;
  }
  (receiver.*left)();
  (receiver.*right)();
  int array[1] = {0};
  int i = 1;
  return array[i];
}

int direct_receiver_adjustments_Bad() {
  if (static_cast<DiamondMember>(static_cast<int (Left::*)()>(&Root::run)) ==
      static_cast<DiamondMember>(static_cast<int (Right::*)()>(&Root::run))) {
    return 0;
  }
  int array[1] = {0};
  int i = 1;
  return array[i];
}

struct VirtualChild : virtual Root {
  int virtual_run() override { return 3; }
};

int call_through_virtual_base_Good(VirtualChild& receiver) {
  int (Root::*nonvirtual)() = &VirtualChild::run;
  int (Root::*virtual_member)() = &Root::virtual_run;
  (receiver.*nonvirtual)();
  (receiver.*virtual_member)();
  return 0;
}

} // namespace member_function_pointer
