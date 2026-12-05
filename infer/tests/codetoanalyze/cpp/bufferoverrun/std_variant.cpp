/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>

// This suite is C++11, before <variant>: a stand-in with the index() of libc++,
// which is variant_npos for a variant left valueless by an exception.
namespace std {
inline namespace __1 {
constexpr size_t variant_npos = static_cast<size_t>(-1);

template <class... Types>
class variant {
 public:
  variant() : __index(0) {}
  size_t index() const noexcept {
    return __index == static_cast<unsigned char>(-1) ? variant_npos : __index;
  }

 private:
  unsigned char __index;
};
} // namespace __1
} // namespace std

enum class Celsius { zero, hundred };
enum class Kelvin { zero, hundred };

static const int kOffsets[2] = {0, 273};

int variant_index_Good(const std::variant<Celsius, Kelvin>& t) {
  return kOffsets[t.index()];
}

int variant_index_Bad(const std::variant<Celsius, Kelvin, int>& t) {
  return kOffsets[t.index()];
}
