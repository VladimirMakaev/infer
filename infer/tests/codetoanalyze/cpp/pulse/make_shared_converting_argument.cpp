/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

// Known false positive. The std::make_shared model looks for the constructor whose parameter
// types the forwarded arguments match exactly. When an argument reaches its parameter only through
// an implicit conversion, no constructor is found, the new object's members stay unknown, and a
// null check of a member the constructor always sets leaves a null branch open. The FP_ row
// disappears when constructor resolution accepts implicit conversions; the exact-match call is
// silent today, and the _bad control's constructor really stores null.

namespace make_shared_converting_argument {

struct Name {
  Name(const char* s) : text(s) {} // NOLINT: converting on purpose
  const char* text;
};

struct Widget {
  Widget(Name name, int* target) : name(name), target(target) {}
  Name name;
  int* target;
};

struct NullWidget {
  NullWidget(Name name) : name(name), target(nullptr) {}
  Name name;
  int* target;
};

int FP_converting_argument_keeps_member_ok() {
  int x = 0;
  auto w = std::make_shared<Widget>("widget", &x);
  if (w->target == nullptr) {
    int* p = nullptr;
    return *p;
  }
  return *w->target;
}

int exact_argument_keeps_member_ok() {
  int x = 0;
  auto w = std::make_shared<Widget>(Name("widget"), &x);
  if (w->target == nullptr) {
    int* p = nullptr;
    return *p;
  }
  return *w->target;
}

int constructor_stores_null_bad() {
  auto w = std::make_shared<NullWidget>(Name("widget"));
  return *w->target;
}

} // namespace make_shared_converting_argument
