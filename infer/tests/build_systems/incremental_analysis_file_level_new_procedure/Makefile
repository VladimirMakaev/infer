# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The incremental analysis must report what the analysis from scratch reports when changed files,
# whose file-level analyses have already reported issues, gain procedures on which no summary
# depends: the first body of a method, and new functions.

TESTS_DIR = ../..

ANALYZER_OPTIONS = --pulse-only --starvation --jobs 1
MODIFIED_FILES_FILE = changed_files.txt
SOURCES = $(wildcard src_v1/*.cpp src_v1/*.h src_v2/*.cpp)
CLEAN_EXTRA += src base.o other.o use.o invalidation_stats.exp.test
INFER_OPTIONS = --changed-files-index $(MODIFIED_FILES_FILE) --incremental-analysis

include $(TESTS_DIR)/differential.make

$(CURRENT_REPORT): $(INFER_CLANG_DEPS) $(SOURCES)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_v1/* src/
	$(QUIET)$(COPY) src_v2/* src/
	$(QUIET)$(INFER_BIN) -P -o $(CURRENT_DIR) $(ANALYZER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/use.cpp src/base.cpp src/other.cpp

$(PREVIOUS_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(CURRENT_REPORT)
	$(QUIET)$(REMOVE_DIR) src $(PREVIOUS_DIR)
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_v1/* src/
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(ANALYZER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/use.cpp src/base.cpp src/other.cpp
	$(QUIET)$(COPY) src_v2/* src/
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(ANALYZER_OPTIONS) $(INFER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/base.cpp src/other.cpp 2>&1 \
	  | { grep "^Incremental analysis: Invalidated" || true; } | cut -f1 -d"[" | sed -e "s/ *$$//" \
	  > invalidation_stats.exp.test

.PHONY: compare_invalidation_stats
compare_invalidation_stats: $(PREVIOUS_REPORT)
	$(QUIET)$(call check_no_diff,invalidation_stats.exp,invalidation_stats.exp.test)

.PHONY: replace_invalidation_stats
replace_invalidation_stats: $(PREVIOUS_REPORT)
	$(COPY) invalidation_stats.exp.test invalidation_stats.exp

test: compare_invalidation_stats
replace: replace_invalidation_stats
