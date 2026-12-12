# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR=../../..

SOURCES = $(sort $(wildcard *.kt))

include $(TESTS_DIR)/java.make

CLEAN_EXTRA = *.class META-INF

# Reading the export back also checks the fields that the code reads are declared: a class the
# capture could not resolve is exported without any.
PARSE_ERROR_PATTERN = syntax error\|is not declared

.PHONY: capture
capture: $(SOURCES) $(INFER_BIN)
	$(QUIET)$(call silent_on_success,Capturing with --store-textual in $(TEST_REL_DIR),\
	  $(REMOVE_DIR) infer-out $(EXPORT_DIR) && \
	  $(INFER_BIN) capture --store-textual --kotlin-capture --project-root $(TESTS_DIR) \
	    -- $(KOTLINC) -nowarn $(KOTLIN_HOME_FLAGS) $(SOURCES))

include $(TESTS_DIR)/export-textual.make
