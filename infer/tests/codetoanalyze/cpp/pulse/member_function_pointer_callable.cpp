/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>

// A pointer to the call operator of a lambda is not the lambda: calling it
// through a [std::function] takes the receiver from the explicit argument.
namespace member_function_pointer_callable {

int call_lambda_member_through_function_ok() {
  int x = 7;
  int* p = &x;
  auto receiver = [p] { return *p; };
  using Lambda = decltype(receiver);
  int (Lambda::*method)() const = &Lambda::operator();
  std::function<int(const Lambda&)> callable(method);
  return callable(receiver);
}

int call_lambda_member_through_function_then_npe_bad() {
  auto receiver = [] { return 5; };
  using Lambda = decltype(receiver);
  int (Lambda::*method)() const = &Lambda::operator();
  std::function<int(const Lambda&)> callable(method);
  if (callable(receiver) == 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace member_function_pointer_callable
