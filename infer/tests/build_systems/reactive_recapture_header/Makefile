# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Captured again, two files that both define the inline function of shared.h keep it the way the
# first capture did (version 3, whose attributes sort last), whichever file is compiled first, and
# the analysis reports what a fresh capture of the new versions reports: a.cpp is captured as
# version 3 and b.cpp as version 2, then both again with --reactive, a.cpp as version 1, a first
# (infer-out-ab) or b first (infer-out).

TESTS_DIR = ../..

INFER_OPTIONS = --pulse-only --project-root $(PROJECT_ROOT)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = shared.h a.cpp b.cpp pair.mk
CLEAN_EXTRA = infer-out-old infer-out-ab infer-out-fresh issues-ab.txt issues-fresh.txt \
  callees-ab.txt callees-ba.txt

include $(TESTS_DIR)/infer.make

PROJECT_ROOT ?= $(TESTS_DIR)

PAIR = $(MAKE) -s -f pair.mk

# the callees stored for [duplicate] in the results directory $(1)
DUPLICATE_CALLEES = $(INFER_BIN) debug -o $(1) --procedures --procedures-callees --select all \
  | awk '/^duplicate/ { found = 1 } found && /callees:/ { print $$2; exit }'

infer-out$(TEST_SUFFIX)/report.json: $(CLANG_DEPS) $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D) $(CLEAN_EXTRA)
	$(QUIET)$(call silent_on_success,Capturing a.cpp as version 3 and b.cpp as version 2,\
	  $(INFER_BIN) capture --project-root $(PROJECT_ROOT) -o infer-out-old -- $(PAIR) ab A=3 B=2)
	$(QUIET)cp -R infer-out-old infer-out-ab && cp -R infer-out-old $(@D)
	$(QUIET)$(call silent_on_success,Capturing them again with a.cpp as version 1 and a first,\
	  $(INFER_BIN) capture --reactive --project-root $(PROJECT_ROOT) -o infer-out-ab -- \
	    $(PAIR) ab A=1 B=2)
	$(QUIET)$(call silent_on_success,Capturing them again with a.cpp as version 1 and b first,\
	  $(INFER_BIN) capture --reactive --project-root $(PROJECT_ROOT) -o $(@D) -- \
	    $(PAIR) ba A=1 B=2)
	$(QUIET)$(call DUPLICATE_CALLEES,infer-out-ab) > callees-ab.txt
	$(QUIET)$(call DUPLICATE_CALLEES,$(@D)) > callees-ba.txt
	$(QUIET)$(call silent_on_success,Checking that both orders keep version 3 of duplicate,\
	  grep -qx variant_three callees-ab.txt && grep -qx variant_three callees-ba.txt \
	  || { cat callees-ab.txt callees-ba.txt; false; })
	$(QUIET)$(call silent_on_success,Capturing the new versions afresh,\
	  $(INFER_BIN) capture --project-root $(PROJECT_ROOT) -o infer-out-fresh -- $(PAIR) ab A=1 B=2)
	$(QUIET)$(call silent_on_success,Analyzing a first,\
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o infer-out-ab)
	$(QUIET)$(call silent_on_success,Analyzing the fresh capture,\
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o infer-out-fresh)
	$(QUIET)$(call silent_on_success,Analyzing b first,\
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o $(@D))
	$(QUIET)$(INFER_BIN) report -q --results-dir infer-out-ab $(INFERPRINT_OPTIONS) issues-ab.txt
	$(QUIET)$(INFER_BIN) report -q --results-dir infer-out-fresh $(INFERPRINT_OPTIONS) \
	  issues-fresh.txt
	$(QUIET)$(call silent_on_success,Checking that a first reports what the fresh capture does,\
	  diff issues-fresh.txt issues-ab.txt)
