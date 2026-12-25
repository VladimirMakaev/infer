/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <utility>

namespace cxx = std;

// Infer's name of a class leaves inline namespaces out, so this user class is
// called std::exception_ptr like the library's handle. It owns a string, so a
// copy of it is not cheap and is still reported. It is in a file of its own
// because Infer keys the classes of a translation unit by that name.
inline namespace abi_string {
namespace std {
struct exception_ptr {
  cxx::string payload;
  exception_ptr(const exception_ptr&);
  ~exception_ptr();
};
} // namespace std
} // namespace abi_string

namespace unnecessary_copy_exception_ptr_lookalike {

class LookalikeMovedIntoField_Bad {
 public:
  explicit LookalikeMovedIntoField_Bad(abi_string::std::exception_ptr value)
      : data_(cxx::move(value)) {}
  abi_string::std::exception_ptr data_;
};

int lookalike_read_by_value_bad(abi_string::std::exception_ptr value) {
  return static_cast<int>(value.payload.size());
}

} // namespace unnecessary_copy_exception_ptr_lookalike
