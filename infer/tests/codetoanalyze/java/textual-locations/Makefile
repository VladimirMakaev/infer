# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The Textual export of a Java capture names its source file and annotates every procedure with
# its native line, so that reading it back can give the native locations. (The re-captured Java
# file itself is still rejected for other reasons: a null constant prints as 0, and javac reuses
# temporaries across branches.)

TESTS_DIR = ../../..
SOURCES = Locations.java
CLEAN_EXTRA = infer-out-native export-out *.class issues.exp.test

include $(TESTS_DIR)/base.make

default: test

issues.exp.test: $(SOURCES) $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-native export-out && \
	$(INFER_BIN) --pulse-only --pulse-report-issues-for-tests --no-progress-bar \
	  --project-root $(TESTS_DIR) --store-textual -o infer-out-native -- $(JAVAC) $(JAVAC_FLAGS) $(SOURCES) && \
	$(INFER_BIN) debug --export-textual export-out --results-dir infer-out-native && \
	{ grep -E '^\.source_file' export-out/Locations.sil ; \
	  grep -E '^define|^\} @' export-out/Locations.sil | sed -E 's/\(.*\) :.*\{/(...) {/' ; } > $@

.PHONY: test
test: issues.exp.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp,$(TEST_REL_DIR)/issues.exp.test)

.PHONY: replace
replace: issues.exp.test
	cp issues.exp.test issues.exp

.PHONY: clean
clean:
	$(REMOVE_DIR) $(CLEAN_EXTRA)
