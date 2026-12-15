# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The library classes are compiled apart and given to javac on the classpath, so with
# --dependencies the capture loads them from there: Entry<N> while translating Caller.java, and
# Tail<N> only while translating Entry<N>.

TESTS_DIR = ../../..
INFER_OPTIONS = --dependencies --pulse-only --debug-exceptions
INFERPRINT_OPTIONS = --issues-tests
SOURCES = Caller.java
LIBRARY_SOURCES = $(sort $(filter-out $(SOURCES),$(wildcard *.java)))
LIBRARY_CLASSES = library-classes
CLEAN_EXTRA += $(LIBRARY_CLASSES) my

include $(TESTS_DIR)/infer.make

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(MAKEFILE_LIST) $(SOURCES) $(LIBRARY_SOURCES)
	$(QUIET)$(REMOVE_DIR) $(LIBRARY_CLASSES)
	$(QUIET)$(MKDIR_P) $(LIBRARY_CLASSES)
	$(QUIET)$(JAVAC) -d $(LIBRARY_CLASSES) $(LIBRARY_SOURCES)
	$(QUIET)$(call silent_on_success,Testing dependency chains in $(TEST_REL_DIR),\
	  $(INFER_BIN) --results-dir $(@D) $(INFER_OPTIONS) -- \
	  $(JAVAC) -cp $(LIBRARY_CLASSES) $(SOURCES))
