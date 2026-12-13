# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The current report is a clean analysis of src_after, the previous one an analysis of src_before
# followed by an incremental analysis of src_after with both files to analyse, so no issue may be
# introduced or fixed between them. b's summary was computed with its call to a cut by a recursion
# cycle that the change in a.cpp removes: it must be invalidated, as if it had loaded a's summary,
# and not be reused as it is.

TESTS_DIR = ../..

MODIFIED_FILES_FILE = changed_files.txt
SOURCES = $(wildcard src_after/*.cpp src_before/*.cpp)
CLEAN_EXTRA += src a.o b.o
INFER_OPTIONS = --pulse-only --changed-files-index $(MODIFIED_FILES_FILE) --incremental-analysis

include $(TESTS_DIR)/differential.make

.PHONY: compare_invalidation_stats
compare_invalidation_stats: $(PREVIOUS_REPORT)
	$(QUIET)$(call check_no_diff,\
	invalidation_stats.exp,\
	invalidation_stats.exp.test)

replace_invalidation_stats: $(PREVIOUS_REPORT)
	$(COPY) invalidation_stats.exp.test invalidation_stats.exp

test: compare_invalidation_stats
replace: replace_invalidation_stats

$(CURRENT_REPORT): $(INFER_CLANG_DEPS) $(SOURCES)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_after/* src/
	$(QUIET)$(INFER_BIN) --pulse-only -P -o $(CURRENT_DIR) -- clang -x c++ -c src/a.cpp src/b.cpp

$(PREVIOUS_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(CURRENT_REPORT)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_before/* src/
	$(QUIET)$(REMOVE_DIR) $(PREVIOUS_DIR)
	$(QUIET)$(INFER_BIN) --pulse-only -P -o $(PREVIOUS_DIR) -- clang -x c++ -c src/a.cpp src/b.cpp
	$(QUIET)$(COPY) src_after/* src/
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(INFER_OPTIONS) -- \
	  clang -x c++ -c src/a.cpp src/b.cpp 2>&1 \
		| grep "^Incremental analysis: Invalidated" | cut -f1 -d"[" > invalidation_stats.exp.test
