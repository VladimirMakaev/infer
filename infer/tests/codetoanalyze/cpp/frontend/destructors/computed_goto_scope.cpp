/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
namespace computed_goto_scope {

struct X {
  ~X() {}
};

// [goto *&&out] is [goto out], which destroys [x]
int constant_target_destroys(bool b) {
  {
    X x;
    if (b) {
      goto*&& out;
    }
  }
  return 0;
out:
  return 1;
}

// so are [goto *__extension__ &&out] and [goto *_Generic(0, int: &&out)]
int extension_target_destroys(bool b) {
  {
    X x;
    if (b) {
      goto* __extension__&& out;
    }
  }
  return 0;
out:
  return 1;
}

int generic_target_destroys(bool b) {
  {
    X x;
    if (b) {
      goto* _Generic(0, int: &&out);
    }
  }
  return 0;
out:
  return 1;
}

// the same in a constructor initializer
struct ConstantTargetInInitializer {
  int value;
  ConstantTargetInInitializer()
      : value(({
          int out = 1;
          {
            X x;
            goto*&& done;
          }
        done:
          out;
        })) {}
};

int constant_target_in_initializer() {
  return ConstantTargetInInitializer().value;
}

} // namespace computed_goto_scope
