# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

# Four runs share one results directory. Run 2 recaptures files without changing the procedures
# that run 3 then edits, or whose definition it removes, and moves a definition to moved_to.c,
# which run 3 recaptures unchanged. Run 4 edits a caller of the removed definition and recaptures
# moved_from.c, which now only declares the moved one. The final report must be that of an
# analysis from scratch, including the finding of the file that is never recaptured.
INFER_OPTIONS = --pulse-only --dump-duplicate-symbols
INCREMENTAL_OPTIONS = --incremental-analysis
INFERPRINT_OPTIONS = --issues-tests
RECAPTURED = src/sibling_edit.c src/noop_recapture.c src/removed_definition.c src/moved_to.c
SOURCES = $(wildcard src_run*/*.c)
CLEAN_EXTRA += src *.o run*.log invalidation_stats.exp.test

include $(TESTS_DIR)/infer.make

infer-out/report.json: $(CLANG_DEPS) $(SOURCES) changed_files*.txt $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) src $(@D)
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_run1/*.c src/
	$(QUIET)$(call silent_on_success,Testing repeated recapture: run 1/4,\
	  $(INFER_BIN) -o $(@D) $(INFER_OPTIONS) -- clang -c src/*.c)
	$(QUIET)$(COPY) src_run2/*.c src/
	$(QUIET)$(INFER_BIN) -o $(@D) $(INFER_OPTIONS) $(INCREMENTAL_OPTIONS) \
	  --changed-files-index changed_files.txt -- clang -c $(RECAPTURED) > run2.log 2>&1
	$(QUIET)$(COPY) src_run3/*.c src/
	$(QUIET)$(INFER_BIN) -o $(@D) $(INFER_OPTIONS) $(INCREMENTAL_OPTIONS) \
	  --changed-files-index changed_files.txt -- clang -c $(RECAPTURED) > run3.log 2>&1
	$(QUIET)$(COPY) src_run4/*.c src/
	$(QUIET)$(INFER_BIN) -o $(@D) $(INFER_OPTIONS) $(INCREMENTAL_OPTIONS) \
	  --changed-files-index changed_files_run4.txt -- \
	  clang -c src/caller_of_removed.c src/moved_from.c > run4.log 2>&1
	$(QUIET)grep -h "^Incremental analysis: Invalidated" run2.log run3.log run4.log \
	  | cut -f1 -d"[" > invalidation_stats.exp.test

.PHONY: compare_invalidation_stats
compare_invalidation_stats: infer-out/report.json
	$(QUIET)$(call check_no_diff,invalidation_stats.exp,invalidation_stats.exp.test)

.PHONY: replace_invalidation_stats
replace_invalidation_stats: infer-out/report.json
	$(COPY) invalidation_stats.exp.test invalidation_stats.exp

test: compare_invalidation_stats
replace: replace_invalidation_stats
