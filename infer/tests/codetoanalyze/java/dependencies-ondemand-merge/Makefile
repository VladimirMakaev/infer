# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Two captures into one results directory: the library's classes as a program of their own, then
# Caller's classes with --dependencies, which captures the library again, as a dependency. A file
# captured as part of a program stays a target, whatever is captured after it, so the library's own
# issue is still reported.

TESTS_DIR = ../../..
INFER_OPTIONS = --pulse-only --debug-exceptions
INFERPRINT_OPTIONS = --issues-tests
SOURCES = Caller.java
BUILD = $(CURDIR)/build
CLEAN_EXTRA = $(BUILD)

include $(TESTS_DIR)/infer.make

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(MAKEFILE_LIST) $(wildcard *.java)
	$(QUIET)$(REMOVE_DIR) $(BUILD)
	$(QUIET)$(MKDIR_P) $(BUILD)/library $(BUILD)/caller
	$(QUIET)$(JAVAC) -g -d $(BUILD)/library Library.java
	$(QUIET)$(JAVAC) -g -d $(BUILD)/caller -cp $(BUILD)/library $(SOURCES)
	$(QUIET)$(call silent_on_success,Testing merged captures of dependencies in $(TEST_REL_DIR),\
	  $(INFER_BIN) capture --results-dir $(@D) $(INFER_OPTIONS) \
	    --generated-classes $(BUILD)/library && \
	  $(INFER_BIN) capture --continue --results-dir $(@D) $(INFER_OPTIONS) --dependencies \
	    --generated-classes $(BUILD)/caller --classpath $(BUILD)/library && \
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS))
