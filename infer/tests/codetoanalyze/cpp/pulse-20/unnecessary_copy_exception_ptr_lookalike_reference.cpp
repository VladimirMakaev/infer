/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <utility>

namespace cxx = std;

// A copy-only user class that Infer also calls std::exception_ptr (inline
// namespaces are left out of the name). Its only member is a reference, not a
// raw pointer like the library's handle, so taking it by value is still
// reported.
inline namespace abi_reference {
namespace std {
struct exception_ptr {
  const cxx::string& text_;
  explicit exception_ptr(const cxx::string& text);
  exception_ptr(const exception_ptr&);
  ~exception_ptr();
};
} // namespace std
} // namespace abi_reference

namespace unnecessary_copy_exception_ptr_lookalike_reference {

cxx::size_t reference_lookalike_read_by_value_bad(
    abi_reference::std::exception_ptr value) {
  return value.text_.size();
}

} // namespace unnecessary_copy_exception_ptr_lookalike_reference
