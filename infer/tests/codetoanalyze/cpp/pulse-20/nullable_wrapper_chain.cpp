/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <initializer_list>
#include <memory>
#include <optional>
#include <string>
#include <utility>

namespace nullable_wrapper_chain {

struct Busy {};

struct Resolver {
  std::optional<std::string> path(const std::string& key) const {
    if (key.empty()) {
      return std::nullopt;
    }
    return key;
  }
};

struct Locked {
  std::shared_ptr<const Resolver> resolver;
};

struct Reader {
  std::shared_ptr<const Locked> locked;

  std::optional<std::string> path(const std::string& key, bool busy) const {
    if (busy) {
      throw Busy{};
    }
    return locked->resolver->path(key);
  }
};

std::unique_ptr<Resolver> make_resolver() {
  return std::make_unique<Resolver>();
}

std::shared_ptr<const Locked> lock(std::shared_ptr<const Resolver> resolver) {
  return resolver ? std::make_shared<const Locked>(Locked{std::move(resolver)})
                  : nullptr;
}

std::unique_ptr<const Reader> read(std::shared_ptr<const Locked> locked) {
  if (!locked) {
    return nullptr;
  }
  return std::make_unique<const Reader>(Reader{std::move(locked)});
}

// FP: non-null results lose their non-nullness through the nullable wrappers
int FP_wrapped_factory_results_ok(const std::string& key, bool busy) {
  auto before = lock(make_resolver());
  auto after = lock(make_resolver());
  int n = 0;
  for (const auto* source : {&after, &before}) {
    std::optional<std::string> path;
    auto reader = read(*source);
    try {
      path = reader->path(key, busy);
    } catch (const Busy&) {
    }
    if (path.has_value() && !path->empty()) {
      n += path->size();
    }
  }
  return n;
}

int null_pointer_bad() {
  int* p = nullptr;
  return *p;
}

} // namespace nullable_wrapper_chain
