/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// This directory's .inferconfig lists std::optional::~optional as aborting. The destructor of
// std::optional<int> is trivial: deleting the optional runs its built-in model, which destroys
// the contained value, and the abort the configuration stands for does not apply.

#include <optional>

void delete_optional_listed_as_abort_ok() {
  auto* o = new std::optional<int>(7);
  delete o;
}

// the contained value is destroyed with the optional
int delete_optional_listed_as_abort_then_use_bad() {
  auto* o = new std::optional<int>(7);
  int* p = &**o;
  delete o;
  return *p;
}

// the analysis goes on after the delete
void leak_after_delete_optional_listed_as_abort_bad() {
  auto* o = new std::optional<int>(7);
  delete o;
  int* q = new int(1);
  *q = 2;
}
