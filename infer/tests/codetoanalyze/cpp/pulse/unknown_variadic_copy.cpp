/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>

namespace unknown_variadic_copy {

// functions without a body that take their arguments in `...`
void log_values(const char* fmt, ...);
void fill_values(const char* fmt, ...);

struct Holder {
  std::string name;
};

// a pointer to const into the copy cannot be written through, so the copy is
// still not modified and the advice stays
void copy_logged_through_variadic_bad(const Holder& holder) {
  std::string copy = holder.name;
  log_values("%s", copy.c_str());
}

// a pointer to non-const into the copy may be written through, so the copy
// may be modified and there is no advice
void copy_passed_mutable_through_variadic_ok(const Holder& holder) {
  std::string copy = holder.name;
  fill_values("%s", &copy[0]);
}

// a constructor without a body is assumed to write only the object it
// constructs, whether its other arguments are declared parameters or passed
// in `...`, so the out-parameter below keeps its null value
struct Initializer {
  Initializer(int tag, ...);
};

void FP_constructor_outparam_through_variadic_ok() {
  int* p = nullptr;
  Initializer init(0, &p);
  *p = 1;
}

} // namespace unknown_variadic_copy
