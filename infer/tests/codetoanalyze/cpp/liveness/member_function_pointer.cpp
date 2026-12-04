/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Taking the address of a member function cannot throw and writes nothing, so
// it does not keep a value alive for a catch block.
namespace member_function_pointer {

struct Worker {
  int get();
};

using Method = int (Worker::*)();

void consume(Method method);

int overwrite_before_any_call_in_try_bad() {
  int result = 17;
  try {
    Method method = &Worker::get;
    result = 23;
    consume(method);
  } catch (...) {
    return result;
  }
  return result;
}

int call_before_overwrite_in_try_ok() {
  int result = 17;
  try {
    Method method = &Worker::get;
    consume(method);
    result = 23;
  } catch (...) {
    return result;
  }
  return result;
}

void unused_member_fn_ptr_bad() { Method method = &Worker::get; }

} // namespace member_function_pointer
