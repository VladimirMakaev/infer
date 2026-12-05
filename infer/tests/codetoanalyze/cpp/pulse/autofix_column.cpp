/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <utility>

// The autofix of an unnecessary copy is placed at the issue's column on the issue's line, read
// from disk. The column comes from the translation unit, so after a #line directive or a line
// marker it can be outside that line: the copy is then reported without an autofix.

// clang-format off
namespace autofix_column {

// the column fits the line: the autofix replaces the copy at that column
struct ColumnFits_Bad {
  ColumnFits_Bad(std::string s) : s_(s) {}
  std::string s_;
};

// the column fits the line: the autofix replaces the copy there, not the text in the comment
struct ColumnFitsComment_Bad {
  ColumnFitsComment_Bad(std::string s) : /* s_(s) */ s_(s) {}
  std::string s_;
};

struct ColumnFits_Ok {
  ColumnFits_Ok(std::string s) : s_(std::move(s)) {}
  std::string s_;
};

// the constructor is on line 10 of autofix_column_short.h for Infer, and its copy is past the end
// of that line
struct LineDirective_Bad {
#line 10 "autofix_column_short.h"
  LineDirective_Bad(std::string s) : s_(s) {}
  std::string s_;
};
#line 43 "autofix_column.cpp"

} // namespace autofix_column

// What follows is the preprocessed form of autofix_column_macro.h as clang -E writes it, with its
// macro expanded and its comments removed.
# 17 "autofix_column_macro.h"
namespace autofix_column {

struct ExpandedMacro_Bad {
  __attribute__((visibility("hidden"))) __attribute__((noinline)) ExpandedMacro_Bad(std::string s) : s_(s) {}
  std::string s_;
};


struct ExpandedMacroComment_Bad {
  __attribute__((visibility("hidden"))) __attribute__((noinline)) ExpandedMacroComment_Bad(std::string s) :   s_(s) {}
  std::string s_;
};


struct ExpandedMacroString_Bad {
  __attribute__((visibility("hidden"))) __attribute__((noinline)) ExpandedMacroString_Bad(std::string s) : s_((s)), note_("s_(s)") {}
  std::string s_;
  const char* note_;
};

struct ExpandedMacro_Ok {
  __attribute__((visibility("hidden"))) __attribute__((noinline)) ExpandedMacro_Ok(std::string s) : s_(std::move(s)) {}
  std::string s_;
};

} // namespace autofix_column
# 76 "autofix_column.cpp"
// clang-format on

namespace autofix_column {

// the constructors above are in other files for Infer, which translates them only when used here
void construct_ok() {
  LineDirective_Bad line_directive(std::string("a"));
  ExpandedMacro_Bad expanded(std::string("b"));
  ExpandedMacroComment_Bad expanded_comment(std::string("c"));
  ExpandedMacroString_Bad expanded_string(std::string("d"));
  ExpandedMacro_Ok expanded_ok(std::string("e"));
}

} // namespace autofix_column
