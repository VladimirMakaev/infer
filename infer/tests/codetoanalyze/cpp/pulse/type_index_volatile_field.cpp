/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false negative. A std::type_index whose field is a volatile pointer is
// not the layout of libstdc++ or libc++: its bodiless constructor keeps the
// treatment of any unknown constructor, which drops the allocation of the new
// object, so the leak is missed.
namespace std {
class type_info {
 public:
  virtual ~type_info();
};

struct type_index {
  type_index(const type_info& info) noexcept;

 private:
  const type_info* volatile _M_target;
};
} // namespace std

namespace type_index_volatile_field {

bool FN_new_index_leaked_bad(const std::type_info& info) {
  std::type_index* index = new std::type_index(info);
  return index != nullptr;
}

} // namespace type_index_volatile_field
