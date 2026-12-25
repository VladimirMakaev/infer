/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <exception>
#include <string>
#include <utility>

namespace cxx = std;

namespace unnecessary_copy_exception_ptr_lookalike_same_tu {

// Uses the library's handle first, so its class is the first one Infer records
// under the name std::exception_ptr in this translation unit.
bool library_handle_first_ok(cxx::exception_ptr p) { return p != nullptr; }

} // namespace unnecessary_copy_exception_ptr_lookalike_same_tu

// Two user classes that Infer also calls std::exception_ptr, since inline
// namespaces are left out of the name. Both own a string.
inline namespace abi_template {
namespace std {
template <class...>
struct exception_ptr {
  cxx::string payload;
  exception_ptr(const exception_ptr&);
  ~exception_ptr();
};
} // namespace std
} // namespace abi_template

inline namespace abi_class {
namespace std {
struct exception_ptr {
  cxx::string payload;
  exception_ptr(const exception_ptr&);
  ~exception_ptr();
};
} // namespace std
} // namespace abi_class

namespace unnecessary_copy_exception_ptr_lookalike_same_tu {

// A specialization, even with no template arguments, is not the library's
// class: its copies are still reported.
class TemplateLookalikeMovedIntoField_Bad {
 public:
  explicit TemplateLookalikeMovedIntoField_Bad(
      abi_template::std::exception_ptr<> value)
      : data_(cxx::move(value)) {}
  abi_template::std::exception_ptr<> data_;
};

// Infer keeps one class per name in a translation unit, the first one it
// records, so this one is analyzed with the library handle's definition and
// its copies are not reported.
class FN_ClassLookalikeMovedIntoField_Bad {
 public:
  explicit FN_ClassLookalikeMovedIntoField_Bad(
      abi_class::std::exception_ptr value)
      : data_(cxx::move(value)) {}
  abi_class::std::exception_ptr data_;
};

} // namespace unnecessary_copy_exception_ptr_lookalike_same_tu
