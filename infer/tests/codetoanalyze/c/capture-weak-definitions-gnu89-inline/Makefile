# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# With -fgnu89-inline, an inline definition that is not extern is emitted as a strong external
# symbol, which is kept over a weak definition of another file, and an extern inline definition is
# only for inlining, so the weak definition is kept over it.

CLANG_OPTIONS = -c -fgnu89-inline
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = callers.c gnu89_inline_definitions.c weak.c

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) --results-dir $(@D) $(INFER_OPTIONS) -- clang $(CLANG_OPTIONS) $(SOURCES))
