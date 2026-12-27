# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# Several files define the same functions, strongly, weakly or inline, and only one definition of
# each is kept. The sources are analyzed in the order below (strong definitions first, inline ones
# last) for issues.exp; check_orders.py captures them again in the reverse order, and file by file
# merged in both orders, and requires the same issues from each. check_continue.py checks the
# definitions kept when a capture continues into a results directory that already has some
# (continue_*.c).

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = callers.c strong_impls_longer_name.c strong_x.c weak_stubs_longer_name.c weak_y.c \
  c11_inline_definitions_longer_name.c c11_inline_x.c \
  c11_external_inline_definitions_longer_name.c c11_ext_inline_x.c
HEADERS = c11_external_inline.h
CONTINUE_SOURCES = $(wildcard continue_*.c)
CLEAN_EXTRA = infer-out-orders infer-out-continue

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(CONTINUE_SOURCES) \
    $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST) check_orders.py check_continue.py
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) --results-dir $(@D) $(INFER_OPTIONS) -- clang $(CLANG_OPTIONS) $(SOURCES))
	$(QUIET)$(call silent_on_success,Capturing $(SOURCES) in other orders,\
	  python3 ./check_orders.py --infer $(INFER_BIN) --reference $(@D) --out infer-out-orders \
	    $(SOURCES) -- $(INFER_OPTIONS))
	$(QUIET)$(call silent_on_success,Continuing captures into results directories,\
	  python3 ./check_continue.py --infer $(INFER_BIN) --out infer-out-continue -- \
	    $(INFER_OPTIONS))
