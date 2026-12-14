/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstring>
#include <string_view>

// A default-constructed view has data() == nullptr and size() == 0.
namespace string_view_default {
char data_bad() {
  std::string_view v;
  return *v.data();
}

char index_bad() {
  std::string_view v;
  return v[0];
}

char copy_bad() {
  std::string_view v;
  std::string_view w(v);
  return *w.data();
}

char assign_bad() {
  std::string_view v("abc");
  v = std::string_view();
  return *v.data();
}

static char first(std::string_view v) { return *v.data(); }

char callee_bad() {
  std::string_view v;
  return first(v);
}

struct Holder {
  std::string_view name;
};

char member_bad() {
  Holder h;
  return *h.name.data();
}

// control: an explicit (nullptr, 0) view is reported without this change
char explicit_null_bad() {
  std::string_view v(nullptr, 0);
  return *v.data();
}

// memcpy's pointers must be valid even for a size of 0, as they must for a
// literal nullptr or an explicit (nullptr, 0) view
void memcpy_empty_bad(char* out) {
  std::string_view v;
  memcpy(out, v.data(), v.size());
}

char literal_ok() {
  std::string_view v("abc");
  return *v.data();
}

char null_checked_ok() {
  std::string_view v;
  if (v.data() == nullptr) {
    return 0;
  }
  return *v.data();
}

char empty_checked_ok() {
  std::string_view v;
  if (v.empty()) {
    return 0;
  }
  return v[0];
}

int index_loop_ok() {
  std::string_view v;
  int n = 0;
  for (size_t i = 0; i < v.size(); i++) {
    n += v[i];
  }
  return n;
}

static char first_or_zero(std::string_view v) {
  return v.empty() ? 0 : *v.data();
}

char callee_checked_ok() {
  std::string_view v;
  return first_or_zero(v);
}

char member_checked_ok() {
  Holder h;
  if (h.name.size() == 0) {
    return 0;
  }
  return *h.name.data();
}

// front() and begin() are not modelled: their library bodies read the view's
// own member, which the model does not write
char FN_front_bad() {
  std::string_view v;
  return v.front();
}
} // namespace string_view_default
