# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The Textual round trip keeps the locations of the native reports: capture natively with
# --store-textual, export, capture the exported files again with --capture-textual, and the
# report must name the same files and lines as the native one.
#
# Each including Makefile must define:
#   TESTS_DIR       relative path to infer/tests
#   SOURCES         the source files
#   NATIVE_CAPTURE  the compiler command that infer runs for the native capture
# and may define:
#   ANALYSIS        the analysis options of both captures (Pulse by default)

include $(TESTS_DIR)/base.make

default: test

ANALYSIS ?= --pulse-only --pulse-report-issues-for-tests --no-progress-bar --project-root $(TESTS_DIR)
CLEAN_EXTRA = infer-out-native infer-out-roundtrip export-out native.exp.test *.class

native.exp.test: $(SOURCES) $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-native infer-out-roundtrip export-out && \
	$(INFER_BIN) $(ANALYSIS) --store-textual -o infer-out-native -- $(NATIVE_CAPTURE) && \
	$(INFER_BIN) report -q -o infer-out-native --issues-tests $@ && \
	$(INFER_BIN) debug --export-textual export-out --results-dir infer-out-native

issues.exp.test: native.exp.test
	$(QUIET)$(INFER_BIN) $(ANALYSIS) --keep-going -o infer-out-roundtrip \
	  $$(for sil in export-out/*.sil; do printf -- '--capture-textual %s ' "$$sil"; done) && \
	$(INFER_BIN) report -q -o infer-out-roundtrip --issues-tests $@

.PHONY: test
test: issues.exp.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp,$(TEST_REL_DIR)/native.exp.test) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp,$(TEST_REL_DIR)/issues.exp.test)

.PHONY: replace
replace: native.exp.test
	cp native.exp.test issues.exp

.PHONY: clean
clean:
	$(REMOVE_DIR) issues.exp.test $(CLEAN_EXTRA)
