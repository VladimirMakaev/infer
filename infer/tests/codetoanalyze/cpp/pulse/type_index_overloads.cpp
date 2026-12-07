/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false negatives. Bodiless constructors of std::type_index that are not
// the standard ones, each class in an inline namespace so that its functions
// have names of their own: they keep the treatment of any unknown constructor,
// which drops the allocation of the new object, so the leaks are missed.
namespace std {
class type_info {
 public:
  virtual ~type_info();
  int code;
};

inline namespace by_value {
class type_index {
 public:
  type_index(const type_info info) noexcept;
  int code() const { return _M_target->code; }

 private:
  const type_info* _M_target;
};
} // namespace by_value

inline namespace variadic {
class type_index {
 public:
  type_index(const type_info& info, ...) noexcept;

 private:
  const type_info* _M_target;
};
} // namespace variadic

inline namespace volatile_reference {
class type_index {
 public:
  type_index(const volatile type_info& info) noexcept;

 private:
  const type_info* _M_target;
};
} // namespace volatile_reference
} // namespace std

namespace type_index_overloads {

// the constructor takes a copy, whose address it must not keep
int by_value_copy_lifetime_ok(const std::type_info& info) {
  std::by_value::type_index index(info);
  return index.code();
}

bool FN_by_value_new_index_leaked_bad(const std::type_info& info) {
  std::by_value::type_index* index = new std::by_value::type_index(info);
  return index != nullptr;
}

bool FN_variadic_new_index_leaked_bad(const std::type_info& info) {
  std::variadic::type_index* index = new std::variadic::type_index(info);
  return index != nullptr;
}

bool FN_volatile_reference_new_index_leaked_bad(const std::type_info& info) {
  std::volatile_reference::type_index* index =
      new std::volatile_reference::type_index(info);
  return index != nullptr;
}

} // namespace type_index_overloads
