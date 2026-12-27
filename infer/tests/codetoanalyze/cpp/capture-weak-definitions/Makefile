# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# Two files define the same C++ functions, strongly and weakly or inline, and only one definition
# of each is kept: which C++ definitions have a known linkage.

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = callers.cpp strong.cpp weak_definitions_longer_name.cpp \
  inline_definitions_longer_name.cpp
HEADERS = weak_definitions.h

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig \
    $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) --results-dir $(@D) $(INFER_OPTIONS) -- clang $(CLANG_OPTIONS) $(SOURCES))
