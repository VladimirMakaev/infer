# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The whole-program starvation analysis of a capture made by a separate `infer capture`, as a build
# system runs it: its reports must be those of a single `infer` run (../starvation-whole-program).

TESTS_DIR = ../../..

INFER_OPTIONS = --starvation-only --starvation-whole-program --debug-exceptions
INFERPRINT_OPTIONS = --issues-tests
SOURCES = $(addprefix ../starvation-whole-program/,Deadlock.java ForNonUiThread.java ForUiThread.java)

include $(TESTS_DIR)/java.make
include $(TESTS_DIR)/infer.make

JAVAC_FLAGS = -g --release 21

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D) && \
	$(call silent_on_success,Testing a separate capture and analysis in $(TEST_REL_DIR),\
	  $(INFER_BIN) capture --project-root $(TESTS_DIR) -o $(@D) -- \
	    $(JAVAC) $(JAVAC_FLAGS) -cp "$(CLASSPATH)" $(SOURCES) && \
	  $(INFER_BIN) analyze --project-root $(TESTS_DIR) -o $(@D) $(INFER_OPTIONS))
