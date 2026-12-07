/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false negative. A std::type_index whose captured layout is neither
// libstdc++'s nor libc++'s, here a field with another name, is not modelled:
// its constructor stays an unknown call, which drops the allocation of the new
// object, so the leak is missed.
namespace std {
typedef __SIZE_TYPE__ size_t;

class type_info {
 public:
  virtual ~type_info();
};

struct type_index {
  type_index(const type_info& rhs) noexcept;

 private:
  const type_info* target_;
};
} // namespace std

namespace type_index_other_layout {

bool FN_new_index_leaked_bad(const std::type_info& info) {
  std::type_index* index = new std::type_index(info);
  return index != nullptr;
}

} // namespace type_index_other_layout
