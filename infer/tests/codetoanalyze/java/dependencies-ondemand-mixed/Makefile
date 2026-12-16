# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Library is captured from source as part of a program, and again from its class file as a
# dependency of Caller. Since the program defines Library, its class file is analysed and reported
# as without the dependency capture, however the two captures are combined.
# check_mixed_captures.py combines them in nine ways (both orders of a recapture, of a merge into
# the first and of a merge into an empty results directory; a dependency capture against a rebuilt
# Library; reactive; incremental) and checks each against the control, the merge of the dependency
# capture into the program's, which is printed below.

TESTS_DIR = ../../..
INFER_OPTIONS = --pulse-only --debug-exceptions
INFERPRINT_OPTIONS = --issues-tests
SOURCES = Caller.java Helper.java Library.java
BUILD = $(CURDIR)/build
CLEAN_EXTRA = $(BUILD)

include $(TESTS_DIR)/infer.make

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(MAKEFILE_LIST) $(SOURCES) check_mixed_captures.py
	$(QUIET)$(call silent_on_success,Testing mixed captures of dependencies in $(TEST_REL_DIR),\
	  python3 ./check_mixed_captures.py --infer $(INFER_BIN) --javac $(JAVAC) --build $(BUILD) \
	    --control $(@D) --infer-options "$(INFER_OPTIONS)")
