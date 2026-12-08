# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# RacerD credit from a caller in another file. The base run sees the caller holding the lock
# (src_after); then the caller drops it (src_before) and only its file is recaptured and analysed
# incrementally. The incremental report must equal a fresh run of the same sources: nothing
# introduced or fixed between them, the helper's race preexisting in both.

TESTS_DIR = ../..

# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c
MODIFIED_FILES_FILE = changed_files.txt
SOURCES = $(wildcard src_after/* src_before/*)
BASE_DIR = infer-out-base
BASE_REPORT = $(BASE_DIR)/report.json
CLEAN_EXTRA += src $(BASE_DIR) caller.o target.o
BOTH = src/target.cpp src/caller.cpp

INFER_OPTIONS = --racerd-only --debug-exceptions --project-root $(CURDIR)
INCREMENTAL_OPTIONS = --changed-files-index $(MODIFIED_FILES_FILE) --incremental-analysis

include $(TESTS_DIR)/differential.make

$(BASE_REPORT): $(INFER_CLANG_DEPS) $(SOURCES)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_after/* src/
	$(QUIET)$(call silent_on_success,Testing cross-file RacerD credit (base run),\
	  $(INFER_BIN) $(INFER_OPTIONS) -o $(BASE_DIR) -- clang $(CLANG_OPTIONS) $(BOTH))

$(CURRENT_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(BASE_REPORT)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_before/* src/
	$(QUIET)$(call silent_on_success,Testing cross-file RacerD credit (fresh run),\
	  $(INFER_BIN) $(INFER_OPTIONS) -o $(CURRENT_DIR) -- clang $(CLANG_OPTIONS) $(BOTH))

$(PREVIOUS_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(CURRENT_REPORT)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_before/* src/
	$(QUIET)$(REMOVE_DIR) $(PREVIOUS_DIR)
	$(QUIET)$(COPY) -r $(BASE_DIR) $(PREVIOUS_DIR)
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(call silent_on_success,Testing cross-file RacerD credit (incremental run),\
	  $(INFER_BIN) $(INFER_OPTIONS) $(INCREMENTAL_OPTIONS) -o $(PREVIOUS_DIR) \
	    -- clang $(CLANG_OPTIONS) src/caller.cpp)
