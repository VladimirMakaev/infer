/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <utility>

namespace cxx = std;

// A user class that Infer also calls std::exception_ptr (inline namespaces are
// left out of the name) and that has the library handle's shape: copy-only,
// one raw pointer. Its copy constructor allocates a new string, so its copies
// are costly, but nothing Infer records about the class tells it apart from
// the library's handle.
inline namespace abi_pointer {
namespace std {
class exception_ptr {
  void* payload_;
  const cxx::string& text() const {
    return *static_cast<const cxx::string*>(payload_);
  }

 public:
  explicit exception_ptr(const cxx::string& text)
      : payload_(new cxx::string(text)) {}
  exception_ptr(const exception_ptr& other)
      : payload_(new cxx::string(other.text())) {}
  ~exception_ptr() { delete static_cast<cxx::string*>(payload_); }
  cxx::size_t size() const { return text().size(); }
};
} // namespace std
} // namespace abi_pointer

namespace unnecessary_copy_exception_ptr_lookalike_pointer {

class FN_PointerLookalikeMovedIntoField_Bad {
 public:
  explicit FN_PointerLookalikeMovedIntoField_Bad(
      abi_pointer::std::exception_ptr value)
      : data_(cxx::move(value)) {}
  abi_pointer::std::exception_ptr data_;
};

cxx::size_t FN_pointer_lookalike_read_by_value_bad(
    abi_pointer::std::exception_ptr value) {
  return value.size();
}

} // namespace unnecessary_copy_exception_ptr_lookalike_pointer
