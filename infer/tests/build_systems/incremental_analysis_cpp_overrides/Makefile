# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The incremental analysis of the second version must report what its analysis from scratch
# reports: the "current" report is the second version analysed from scratch, the "previous" one
# the first version analysed from scratch, then the second version analysed incrementally.

TESTS_DIR = ../..

# one worker, so that the same procedure is always the first to ask about [Derived]
ANALYZER_OPTIONS = --pulse-only --jobs 1
MODIFIED_FILES_FILE = changed_files.txt
SOURCES = $(wildcard src_v1/*.cpp src_v1/*.h src_v2/*.cpp src_v2/*.h)
CLEAN_EXTRA += src base.o use.o
INFER_OPTIONS = --changed-files-index $(MODIFIED_FILES_FILE) --incremental-analysis

include $(TESTS_DIR)/differential.make

$(CURRENT_REPORT): $(INFER_CLANG_DEPS) $(SOURCES)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_v2/* src/
	$(QUIET)$(INFER_BIN) -P -o $(CURRENT_DIR) $(ANALYZER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/use.cpp src/base.cpp

$(PREVIOUS_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(CURRENT_REPORT)
	$(QUIET)$(REMOVE_DIR) src $(PREVIOUS_DIR)
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_v1/* src/
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(ANALYZER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/use.cpp src/base.cpp
	$(QUIET)$(COPY) src_v2/* src/
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(ANALYZER_OPTIONS) $(INFER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/base.cpp
