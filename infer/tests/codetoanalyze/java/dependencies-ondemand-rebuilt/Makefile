# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The program captured lib.Library from source; Caller is captured with --dependencies against a
# rebuilt Library that shares no method with it. The rebuilt class file still holds a class of the
# program, so it is analysed and reported as without --dependencies, however the two captures are
# combined. check_rebuilt.py combines them in five ways and checks each against the control, the
# merge of the dependency capture into the program's, which is printed below.

TESTS_DIR = ../../..
INFER_OPTIONS = --pulse-only --debug-exceptions
INFERPRINT_OPTIONS = --issues-tests
SOURCES = Caller.java Library.java
BUILD = $(CURDIR)/build
CLEAN_EXTRA = $(BUILD)

include $(TESTS_DIR)/infer.make

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(MAKEFILE_LIST) $(SOURCES) check_rebuilt.py
	$(QUIET)$(call silent_on_success,Testing a rebuilt program class in $(TEST_REL_DIR),\
	  python3 ./check_rebuilt.py --infer $(INFER_BIN) --javac $(JAVAC) --build $(BUILD) \
	    --control $(@D) --infer-options "$(INFER_OPTIONS)")
