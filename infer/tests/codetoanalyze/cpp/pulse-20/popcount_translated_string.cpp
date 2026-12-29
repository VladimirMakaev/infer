/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>

namespace popcount_translated_string {
struct Bits {
  unsigned value;
};
} // namespace popcount_translated_string

// stands for a std::popcount whose standard library body is translated, as
// with --headers; <string> already declares the library's own
namespace std {
int popcount(popcount_translated_string::Bits bits) noexcept {
  return __builtin_popcount(bits.value);
}
} // namespace std

namespace popcount_translated_string {

// the call is analysed as usual and leaves the strings alone
int strings_equal_after_translated_popcount_ok(Bits bits) {
  std::string left("hello");
  std::string right("hello");
  int count = std::popcount(bits);
  if (left == right) {
    return count;
  }
  int* p = nullptr;
  return *p;
}

} // namespace popcount_translated_string
