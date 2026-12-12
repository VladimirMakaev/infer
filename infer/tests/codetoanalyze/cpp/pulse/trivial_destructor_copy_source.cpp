/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// A copy of a vector reached through a temporary handle. The handle's destructor, defaulted on its
// first declaration, is trivial and has no body, and its call at the end of the full expression
// has no effect, so the source of the copy is not modified after the copy.

namespace trivial_destructor_copy_source {

struct Store {
  std::vector<int> values;
};

class Handle {
 public:
  Handle() = delete;
  explicit Handle(const Store* store) : store_(store) {}
  ~Handle() = default;
  const std::vector<int>& values() const;

 private:
  const Store* store_;
};

const std::vector<int>& Handle::values() const {
  static const std::vector<int> empty;
  return store_ ? store_->values : empty;
}

struct Owner {
  Store store;
  Handle handle() const { return Handle(&store); }
};

// the copy is only read and the vector outlives the temporary handle: `const auto&` would do
size_t copy_through_temporary_handle_bad(const Owner& owner) {
  const auto values = owner.handle().values();
  return values.size();
}

size_t copy_through_temporary_handle_modified_ok(const Owner& owner) {
  auto values = owner.handle().values();
  values.push_back(1);
  return values.size();
}

size_t reference_through_temporary_handle_ok(const Owner& owner) {
  const auto& values = owner.handle().values();
  return values.size();
}

} // namespace trivial_destructor_copy_source
