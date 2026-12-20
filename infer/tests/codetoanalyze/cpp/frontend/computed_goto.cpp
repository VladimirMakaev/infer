/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace std {
struct bad_optional_access {};
template <class T>
struct optional {
  T value();
};
} // namespace std

namespace computed_goto {

// the call the computed goto reaches gets its exceptional edge
int value_after_computed_goto(std::optional<int> maybe) {
  try {
    void* dest = &&target;
    goto* dest;
  target:
    return maybe.value();
  } catch (const std::bad_optional_access&) {
    return 0;
  }
}

// a computed goto in a constructor initializer reaches its label
struct InitializerJump {
  int value;
  InitializerJump(int x)
      : value(({
          void* dest = x ? &&ready : &&other;
          goto* dest;
        other:
          x++;
        ready:
          x;
        })) {}
};

int initializer_jump(int x) { return InitializerJump(x).value; }

// the labels of a lambda are not targets of the computed gotos around it
int lambda_labels(int i) {
  static void* const outer_targets[] = {&&outer, &&other};
  auto f = [](int j) {
    static void* const inner_targets[] = {&&in1, &&in2};
    goto* inner_targets[j & 1];
  in1:
    return j;
  in2:
    return 0;
  };
  goto* outer_targets[i & 1];
other:
  i++;
outer:
  return f(i);
}

} // namespace computed_goto
