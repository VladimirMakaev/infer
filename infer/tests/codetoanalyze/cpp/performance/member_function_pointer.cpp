/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Taking the address of a member function costs nothing beyond the store of
// the value.
namespace member_function_pointer {

struct Worker {
  int get();
};

using Method = int (Worker::*)();

Method member_fn_ptr_constant() {
  Method method = &Worker::get;
  return method;
}

Method member_fn_ptr_in_loop_linear(int n) {
  Method result = nullptr;
  for (int i = 0; i < n; ++i) {
    result = &Worker::get;
  }
  return result;
}

} // namespace member_function_pointer
