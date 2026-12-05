/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <string>
#include <utility>

// The end of autofix_column.cpp is the preprocessed form of the code below, with ATTRIBUTES
// expanded: the copies are further right there than the ends of the lines of this file.
#define ATTRIBUTES __attribute__((visibility("hidden"))) __attribute__((noinline))

namespace autofix_column {

struct ExpandedMacro_Bad {
  ATTRIBUTES ExpandedMacro_Bad(std::string s) : s_(s) {}
  std::string s_;
};

// the text of the autofix is also in a comment, before the copy
struct ExpandedMacroComment_Bad {
  ATTRIBUTES ExpandedMacroComment_Bad(std::string s) : /* s_(s) */ s_(s) {}
  std::string s_;
};

// the text of the autofix is only in a string literal
struct ExpandedMacroString_Bad {
  ATTRIBUTES ExpandedMacroString_Bad(std::string s) : s_((s)), note_("s_(s)") {}
  std::string s_;
  const char* note_;
};

struct ExpandedMacro_Ok {
  ATTRIBUTES ExpandedMacro_Ok(std::string s) : s_(std::move(s)) {}
  std::string s_;
};

} // namespace autofix_column
