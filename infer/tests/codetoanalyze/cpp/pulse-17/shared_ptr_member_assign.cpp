/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <mutex>

namespace shared_ptr_member_assign {

struct Registry {
  std::mutex mutex;
  unsigned next{0};
};

struct FP_StaticBorrowOk {
  std::shared_ptr<Registry> registry;
  unsigned order;

  // FP: the member keeps a self-assignment case holding its constructor's null
  FP_StaticBorrowOk() {
    static const auto cache = std::make_shared<Registry>();
    registry = cache;
    std::lock_guard lock(registry->mutex);
    order = registry->next++;
  }
};

struct DirectBorrowOk {
  std::shared_ptr<Registry> registry;
  unsigned order;

  DirectBorrowOk() {
    registry = std::make_shared<Registry>();
    std::lock_guard lock(registry->mutex);
    order = registry->next++;
  }
};

// Only param_borrow_ok can construct it, and it always passes a fresh object.
struct FP_ParamBorrowOk {
  std::shared_ptr<Registry> registry;
  unsigned order;

 private:
  friend unsigned param_borrow_ok();

  // FP: the member keeps a self-assignment case holding its constructor's null
  explicit FP_ParamBorrowOk(const std::shared_ptr<Registry>& src) {
    registry = src;
    std::lock_guard lock(registry->mutex);
    order = registry->next++;
  }
};

unsigned param_borrow_ok() {
  FP_ParamBorrowOk borrow(std::make_shared<Registry>());
  return borrow.order;
}

unsigned empty_bad() {
  const std::shared_ptr<Registry> empty;
  return empty->next;
}

} // namespace shared_ptr_member_assign
