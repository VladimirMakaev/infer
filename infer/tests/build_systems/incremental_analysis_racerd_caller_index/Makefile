# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# RacerD credits a protected helper from every caller recorded at capture. The first run sees an
# unlocked caller of the helper and of probe(), the incremental run sees the same file with both
# calls removed. The helper must then be credited as in a fresh run, so its race is "introduced"
# in the first run only, and the caller table must hold no row for probe(), which has no caller
# left.

TESTS_DIR = ../..

# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c
MODIFIED_FILES_FILE = changed_files.txt
SOURCES = $(wildcard src_after/*.cpp src_before/*.cpp)
CLEAN_EXTRA += src indexed_callees.exp.test \
  $(foreach source,$(wildcard src_after/*.cpp),$(basename $(notdir $(source))).o)

INFER_OPTIONS = --racerd-only --debug-exceptions --project-root $(CURDIR)
INCREMENTAL_OPTIONS = --changed-files-index $(MODIFIED_FILES_FILE) --incremental-analysis

include $(TESTS_DIR)/differential.make

$(CURRENT_REPORT): $(INFER_CLANG_DEPS) $(SOURCES)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_after/* src/
	$(QUIET)$(call silent_on_success,Testing incremental RacerD caller index (first run),\
	  $(INFER_BIN) $(INFER_OPTIONS) -o $(CURRENT_DIR) -- clang $(CLANG_OPTIONS) src/*.cpp)

$(PREVIOUS_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(CURRENT_REPORT)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_before/* src/
	$(QUIET)$(REMOVE_DIR) $(PREVIOUS_DIR)
	$(QUIET)$(COPY) -r $(CURRENT_DIR) $(PREVIOUS_DIR)
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(call silent_on_success,Testing incremental RacerD caller index (incremental run),\
	  $(INFER_BIN) $(INFER_OPTIONS) $(INCREMENTAL_OPTIONS) -o $(PREVIOUS_DIR) \
	    -- clang $(CLANG_OPTIONS) src/*.cpp)

indexed_callees.exp.test: $(PREVIOUS_REPORT)
	$(QUIET)python3 indexed_callees.py $(PREVIOUS_DIR) Counter > $@

.PHONY: compare_indexed_callees
compare_indexed_callees: indexed_callees.exp.test
	$(QUIET)$(call check_no_diff,indexed_callees.exp,indexed_callees.exp.test)

.PHONY: replace_indexed_callees
replace_indexed_callees: indexed_callees.exp.test
	$(COPY) indexed_callees.exp.test indexed_callees.exp

test: compare_indexed_callees
replace: replace_indexed_callees
