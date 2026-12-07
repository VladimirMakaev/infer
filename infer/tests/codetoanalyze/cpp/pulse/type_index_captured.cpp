/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A std::type_index with libstdc++'s layout whose constructor has a body in the
// program: the body is analysed as usual, not replaced by the model of the
// bodiless library constructor. The inline namespace gives the class functions
// of their own, as libc++'s does, apart from the stand-in of
// type_index_model.cpp.
namespace std {
typedef __SIZE_TYPE__ size_t;

class type_info {
 public:
  virtual ~type_info();
};

inline namespace type_index_captured_abi {
struct type_index {
  type_index(const type_info& __rhs) noexcept;

 private:
  const type_info* _M_target;
};
} // namespace type_index_captured_abi
} // namespace std

namespace type_index_captured {
int value = 1;
int* last;
bool clear;
} // namespace type_index_captured

std::type_index::type_index(const std::type_info& __rhs) noexcept
    : _M_target(&__rhs) {
  type_index_captured::last =
      type_index_captured::clear ? nullptr : &type_index_captured::value;
}

namespace type_index_captured {

int constructor_body_kept_bad(const std::type_info& info) {
  last = &value;
  clear = true;
  std::type_index index(info);
  return *last;
}

int constructor_body_kept_ok(const std::type_info& info) {
  last = nullptr;
  clear = false;
  std::type_index index(info);
  return *last;
}

} // namespace type_index_captured
