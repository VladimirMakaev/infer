/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// defined in repeated_base.cpp, which never returns from it
void die();

int deref_after_die_ok() {
  int* p = nullptr;
  die();
  return *p;
}

int deref_without_die_bad() {
  int* p = nullptr;
  return *p;
}
