# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# A file captured again into the results of an earlier capture replaces the procedures that the
# earlier capture stored in it, also when the new version of a procedure is smaller: a copy of
# caller.c is captured, replaced by caller_ok.c and captured again with --reactive, and the
# analysis sees the new version. Two compiles of one such file in a build compete only with each
# other, in either order, also when one of them does not define the procedure and when the list of
# the procedures of the file was too large to store: twice.c.

TESTS_DIR = ../..

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --project-root $(PROJECT_ROOT)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = caller.c caller_ok.c twice.c twice.mk
# the file captured twice, at the same path
WORK = recaptured
TWICE_ORDERS = 1-2 2-1 1-3 3-1
CUT_ORDERS = 1-3 3-1
CLEAN_EXTRA = $(WORK) callees-*.txt infer-out-twice $(TWICE_ORDERS:%=infer-out-twice-%) \
  infer-out-twice-cut $(CUT_ORDERS:%=infer-out-twice-cut-%) twice-cut-names.txt

include $(TESTS_DIR)/infer.make

PROJECT_ROOT ?= $(TESTS_DIR)

# the callees stored for the procedure $(2) in the results directory $(1)
CALLEES = $(INFER_BIN) debug -o $(1) --procedures --procedures-callees --select all \
  | awk '/^$(2)/ { found = 1 } found && /callees:/ { print $$2; exit }'

# Recapture twice.c, stored as version 0 in infer-out-$(3), in one build compiling version $(1) and
# then $(2). Version 1 wins in every order: of versions 1 and 2 it is the one a fresh capture keeps
# (its attributes sort last), and version 3 does not define [twice].
define recapture_twice
	$(QUIET)$(REMOVE_DIR) infer-out-$(3)-$(1)-$(2) && cp -R infer-out-$(3) infer-out-$(3)-$(1)-$(2)
	$(QUIET)$(call silent_on_success,Capturing twice.c again as versions $(1) and $(2) in one build,\
	  $(INFER_BIN) capture --reactive --project-root $(PROJECT_ROOT) -o infer-out-$(3)-$(1)-$(2) \
	    -- $(MAKE) -s -B -f twice.mk FIRST=$(1) SECOND=$(2))
	$(QUIET)$(call CALLEES,infer-out-$(3)-$(1)-$(2),twice) > callees-$(3)-$(1)-$(2).txt
	$(QUIET)$(call silent_on_success,Checking that version 1 of twice is stored,\
	  grep -qx first_helper callees-$(3)-$(1)-$(2).txt || { cat callees-$(3)-$(1)-$(2).txt; false; })
endef

infer-out$(TEST_SUFFIX)/report.json: $(CLANG_DEPS) $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D) $(WORK)
	$(QUIET)mkdir -p $(WORK) && cp caller.c $(WORK)/caller.c
	$(QUIET)$(call silent_on_success,Capturing the first version,\
	  $(INFER_BIN) capture --project-root $(PROJECT_ROOT) -o $(@D) -- \
	    clang $(CLANG_OPTIONS) $(WORK)/caller.c -o /dev/null)
	$(QUIET)$(call CALLEES,$(@D),caller) > callees-v1.txt
	$(QUIET)$(call silent_on_success,Checking that caller calls helper_one in the first version,\
	  grep -qx helper_one callees-v1.txt || { cat callees-v1.txt; false; })
	$(QUIET)cp caller_ok.c $(WORK)/caller.c
	$(QUIET)$(call silent_on_success,Capturing the second version with --reactive,\
	  $(INFER_BIN) capture --reactive --project-root $(PROJECT_ROOT) -o $(@D) -- \
	    clang $(CLANG_OPTIONS) $(WORK)/caller.c -o /dev/null)
	$(QUIET)$(call CALLEES,$(@D),caller) > callees-v2.txt
	$(QUIET)$(call silent_on_success,Checking that caller calls helper_two in the second version,\
	  grep -qx helper_two callees-v2.txt || { cat callees-v2.txt; false; })
	$(QUIET)$(call silent_on_success,Capturing version 0 of twice.c,\
	  $(INFER_BIN) capture --project-root $(PROJECT_ROOT) -o infer-out-twice -- \
	    clang $(CLANG_OPTIONS) twice.c -o /dev/null -DVARIANT=0)
	$(call recapture_twice,1,2,twice)
	$(call recapture_twice,2,1,twice)
	$(call recapture_twice,1,3,twice)
	$(call recapture_twice,3,1,twice)
	$(QUIET)$(call silent_on_success,Capturing version 0 of twice.c with small blobs,\
	  $(INFER_BIN) capture --sqlite-max-blob-size 4096 --project-root $(PROJECT_ROOT) \
	    -o infer-out-twice-cut -- clang $(CLANG_OPTIONS) twice.c -o /dev/null -DVARIANT=0)
	$(QUIET)$(INFER_BIN) debug -o infer-out-twice-cut --source-files \
	  --source-files-procedure-names > twice-cut-names.txt
	$(QUIET)$(call silent_on_success,Checking that the list of the procedures of twice.c is empty,\
	  ! grep -q filler_function twice-cut-names.txt || { cat twice-cut-names.txt; false; })
	$(call recapture_twice,1,3,twice-cut)
	$(call recapture_twice,3,1,twice-cut)
	$(QUIET)$(call silent_on_success,Analyzing the second version of caller.c,\
	  $(INFER_BIN) analyze --reactive $(INFER_OPTIONS) -o $(@D))
