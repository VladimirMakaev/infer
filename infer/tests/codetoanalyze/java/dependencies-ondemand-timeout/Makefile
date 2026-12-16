# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# With --timeout-total the files captured as dependencies stay analysis targets, as without
# --dependencies, so that a long chain of calls into a dependency does not spend the budget of the
# procedure of the program that calls it. See check_timeout.py.

TESTS_DIR = ../../..
INFER_OPTIONS = --pulse-only --debug-exceptions
# without the traces, which go through the 350 calls of the chain
INFERPRINT_OPTIONS = --issues-tests-fields "file,procedure,line_offset,bug_type,bucket,severity" \
  --issues-tests
SOURCES = Budget.java
BUILD = $(CURDIR)/build
CLEAN_EXTRA = $(BUILD)

include $(TESTS_DIR)/infer.make

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(MAKEFILE_LIST) $(SOURCES) check_timeout.py
	$(QUIET)$(call silent_on_success,Testing --timeout-total with dependencies in $(TEST_REL_DIR),\
	  python3 ./check_timeout.py --infer $(INFER_BIN) --javac $(JAVAC) --build $(BUILD) \
	    --results-dir $(@D) --infer-options "$(INFER_OPTIONS)")
