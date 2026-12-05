# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The Textual export of a Java capture keeps the kinds of Java's primitive types in signatures and
# casts, and the exported file reads back.

TESTS_DIR = ../../..
SOURCES = Kinds.java
CLEAN_EXTRA = infer-out-native infer-out-roundtrip export-out *.class issues.exp.test

include $(TESTS_DIR)/base.make

default: test

issues.exp.test: $(SOURCES) $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-native infer-out-roundtrip export-out && \
	$(INFER_BIN) capture --no-progress-bar --project-root $(TESTS_DIR) --store-textual \
	  -o infer-out-native -- $(JAVAC) $(JAVAC_FLAGS) $(SOURCES) && \
	$(INFER_BIN) debug --export-textual export-out --results-dir infer-out-native && \
	$(INFER_BIN) capture --no-progress-bar -o infer-out-roundtrip \
	  --capture-textual export-out/Kinds.sil && \
	{ grep -E '^define' export-out/Kinds.sil | sed -E 's/\.source_file = "[^"]*" //; s/ \{( @.*)?$$//' \
	    | LC_ALL=C sort ; \
	  grep -E '__sil_cast' export-out/Kinds.sil | sed -E 's/^ *//; s/ @[0-9]+$$//' \
	    | LC_ALL=C sort ; } > $@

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
