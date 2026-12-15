/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include "main.h"

#include "external/external_lib.h"
#include "exclude_dir/lib.h"

int main() {
  internal::fun(1); // internal::fun definition should be translated
  internal_exclude::fun(1); // internal_exclude::fun shouldn't be translated
  external::fun(1); // external::fun definition shouldn't be translated
  std::string s("1234"); // string::string shouldn't be translated (there is no
  // model for it)
}

// an excluded header reached only through a symbolic link to its directory
#include "../tsrc_symlink/exclude_dir/via_link.h"

namespace spelled_twice {
int first(int a);
int second(int a);
} // namespace spelled_twice

int through_link() {
  int x = spelled_twice::first(1); // spelled_twice::first should be translated
  int y = spelled_twice::second(1); // spelled_twice::second should be translated
  return internal_exclude_via_link::fun(x + y); // shouldn't be translated
}

// the same project header under two spellings of its path, as presumed
// locations: directly and through a symbolic link to its directory (the
// Makefile defines both spellings as absolute paths)
#line 10 SPELLED_TWICE_DIRECT
namespace spelled_twice {
int first(int a) { return a; }
} // namespace spelled_twice
#line 20 SPELLED_TWICE_VIA_LINK
namespace spelled_twice {
int second(int a) { return a; }
} // namespace spelled_twice
