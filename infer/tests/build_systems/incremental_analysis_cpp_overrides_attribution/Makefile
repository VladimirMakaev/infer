# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Identical procedures must depend on the same things, whichever of them first asks whether the
# class of a local object has an overridden method. From the first version analysed from scratch
# ("clean"), and from that analysis with the [*_first] or the [*_second] procedures analysed again
# on their own, so that they ask first ("first", "second"), invalidation.exp lists the summaries
# that two changes invalidate: giving [LeftNoBody::left()] a body ("left") and giving
# [NoBody::get()] one ("nobody"). The incremental analysis of src_v2 must also report what its
# analysis from scratch reports.

TESTS_DIR = ../..

ANALYZER_OPTIONS = --pulse-only --jobs 1
MODIFIED_FILES_FILE = changed_files.txt
SOURCES = $(wildcard src_v1/*.cpp src_v1/*.h src_v2/*.cpp src_v2_left/*.cpp src_v2_nobody/*.cpp)
HISTORIES = clean first second
CHANGES = left nobody
CLEAN_EXTRA += src base.o use.o infer-out-clean* infer-out-first* infer-out-second* *.log
INFER_OPTIONS = --changed-files-index $(MODIFIED_FILES_FILE)

include $(TESTS_DIR)/differential.make

$(CURRENT_REPORT): $(INFER_CLANG_DEPS) $(SOURCES)
	$(QUIET)$(REMOVE_DIR) src
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_v1/* src/
	$(QUIET)$(COPY) src_v2/* src/
	$(QUIET)$(INFER_BIN) -P -o $(CURRENT_DIR) $(ANALYZER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/use.cpp src/base.cpp

# for each history and change: the count of invalidated nodes of the dependency graph, then their
# names
$(PREVIOUS_REPORT): $(INFER_CLANG_DEPS) $(SOURCES) $(CURRENT_REPORT)
	$(QUIET)$(REMOVE_DIR) src $(PREVIOUS_DIR) infer-out-clean* infer-out-first* infer-out-second*
	$(QUIET)$(REMOVE) invalidation.exp.test
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_v1/* src/
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(ANALYZER_OPTIONS) -- \
	  clang++ -std=c++17 -c src/use.cpp src/base.cpp
	$(QUIET)set -e; for history in $(HISTORIES); do \
	  $(COPY) -r $(PREVIOUS_DIR) infer-out-$$history; \
	  if [ $$history != clean ]; then \
	    $(INFER_BIN) analyze -o infer-out-$$history $(ANALYZER_OPTIONS) --reanalyze \
	      --procedures-filter ".*:.*_$$history" > $$history.log 2>&1; \
	  fi; \
	  for change in $(CHANGES); do \
	    out=infer-out-$$history-$$change; \
	    $(COPY) -r infer-out-$$history $$out; \
	    $(COPY) src_v1/* src/; \
	    $(COPY) src_v2_$$change/* src/; \
	    $(INFER_BIN) capture --mark-unchanged-procs -o $$out $(INFER_OPTIONS) -- \
	      clang++ -std=c++17 -c src/base.cpp > $$history-$$change.log 2>&1; \
	    $(INFER_BIN) analyze --invalidate-only --debug-level-analysis 1 -o $$out \
	      $(ANALYZER_OPTIONS) $(INFER_OPTIONS) >> $$history-$$change.log 2>&1; \
	    grep "^Incremental analysis: Invalidated" $$history-$$change.log | cut -f1 -d"[" \
	      | sed -e "s/ *$$//; s/^/$$history $$change: /" >> invalidation.exp.test; \
	    { grep -o '"[^"]*flag=true' $$out/analysis_dependency_invalidation_graph.dot || true; } \
	      | sed -e 's/^"//; s/[{(].*//' | sort | sed -e "s/^/$$history $$change:   /" \
	      >> invalidation.exp.test; \
	  done; \
	done
	$(QUIET)$(COPY) src_v1/* src/
	$(QUIET)$(COPY) src_v2/* src/
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(INFER_BIN) -P -o $(PREVIOUS_DIR) $(ANALYZER_OPTIONS) $(INFER_OPTIONS) \
	  --incremental-analysis -- clang++ -std=c++17 -c src/base.cpp

.PHONY: compare_invalidation
compare_invalidation: $(PREVIOUS_REPORT)
	$(QUIET)$(call check_no_diff,invalidation.exp,invalidation.exp.test)

.PHONY: replace_invalidation
replace_invalidation: $(PREVIOUS_REPORT)
	$(COPY) invalidation.exp.test invalidation.exp

test: compare_invalidation
replace: replace_invalidation
