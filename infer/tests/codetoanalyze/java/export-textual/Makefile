# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR=../../..

SOURCES = $(sort $(wildcard *.java))

include $(TESTS_DIR)/java.make

CLEAN_EXTRA = *.class

JAVAC_FLAGS = -g --release 21

.PHONY: capture
capture: $(SOURCES) $(INFER_BIN)
	$(QUIET)$(call silent_on_success,Capturing with --store-textual in $(TEST_REL_DIR),\
	  $(REMOVE_DIR) infer-out $(EXPORT_DIR) && \
	  $(INFER_BIN) capture --store-textual --project-root $(TESTS_DIR) \
	    -- $(JAVAC) $(JAVAC_FLAGS) $(SOURCES))

include $(TESTS_DIR)/export-textual.make

# The native analysis of a --store-textual capture keeps its findings, also in a procedure whose
# Textual copy is only a declaration. It uses its own results directory because the parse step
# re-captures the exported files into infer-out.
issues.exp.test: $(SOURCES) $(INFER_BIN)
	$(QUIET)$(REMOVE_DIR) infer-out-native && \
	$(INFER_BIN) --store-textual --pulse-only --project-root $(TESTS_DIR) -o infer-out-native \
	  -- $(JAVAC) $(JAVAC_FLAGS) $(SOURCES) && \
	$(INFER_BIN) report -q -o infer-out-native --issues-tests $@

# A procedure using an unsupported construct is exported as a declaration; the others stay
# definitions, also those that throw or catch exceptions.
textual.exp.test: export
	$(QUIET)sed -nE 's/^(declare|define) (Unsupported|Exceptions)\.([^ (]+)\(.*/\1 \2.\3/p' \
	  $(EXPORT_DIR)/Exceptions.sil $(EXPORT_DIR)/Unsupported.sil | LC_ALL=C sort > $@

.PHONY: check_native check_textual_structure
check_native: issues.exp.test
	$(QUIET)diff -u issues.exp issues.exp.test

check_textual_structure: textual.exp.test
	$(QUIET)diff -u textual.exp textual.exp.test

test: check_native check_textual_structure

CLEAN_EXTRA += issues.exp.test textual.exp.test infer-out-native
