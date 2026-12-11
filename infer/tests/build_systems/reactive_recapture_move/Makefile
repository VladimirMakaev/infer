# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Functions that move from one file to another between two captures are stored from their new file,
# whichever of the two files is compiled first: owner.c and destination.c are captured, replaced by
# owner_moved.c and destination_moved.c, and captured again with --reactive, owner first
# (infer-out-od) or destination first (infer-out); both report what a fresh capture reports.

TESTS_DIR = ../..

INFER_OPTIONS = --pulse-only --project-root $(PROJECT_ROOT)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = owner.c owner_moved.c destination.c destination_moved.c order.mk
# the files captured twice, at the same paths
WORK = moving
CLEAN_EXTRA = $(WORK) infer-out-old infer-out-od infer-out-fresh issues-od.txt issues-fresh.txt \
  stored-*.txt

include $(TESTS_DIR)/infer.make

PROJECT_ROOT ?= $(TESTS_DIR)

ORDER = $(MAKE) -s -f order.mk
DESTINATION = $(TEST_REL_DIR)/$(WORK)/destination.c

# the file whose capture stored the procedure $(2) in the results directory $(1)
STORED_IN = $(INFER_BIN) debug -o $(1) --procedures --procedures-callees --select all \
  | awk '/^$(2)$$/ { found = 1 } found && /source_file:/ { print $$2; exit }'

# check that the results directory $(1) stores [moved] and [guard] from destination.c
define check_stored
	$(QUIET)$(call STORED_IN,$(1),moved) > stored-$(2).txt
	$(QUIET)$(call STORED_IN,$(1),guard) >> stored-$(2).txt
	$(QUIET)$(call silent_on_success,Checking that $(2) stores moved and guard from destination.c,\
	  test "$$(sort -u stored-$(2).txt)" = "$(DESTINATION)" || { cat stored-$(2).txt; false; })
endef

infer-out$(TEST_SUFFIX)/report.json: $(CLANG_DEPS) $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D) $(CLEAN_EXTRA)
	$(QUIET)mkdir -p $(WORK) && cp owner.c destination.c $(WORK)/
	$(QUIET)$(call silent_on_success,Capturing the first versions,\
	  $(INFER_BIN) capture --project-root $(PROJECT_ROOT) -o infer-out-old -- $(ORDER) od)
	$(QUIET)cp owner_moved.c $(WORK)/owner.c && cp destination_moved.c $(WORK)/destination.c
	$(QUIET)cp -R infer-out-old infer-out-od && cp -R infer-out-old $(@D)
	$(QUIET)$(call silent_on_success,Capturing the second versions again with owner first,\
	  $(INFER_BIN) capture --reactive --project-root $(PROJECT_ROOT) -o infer-out-od -- $(ORDER) od)
	$(QUIET)$(call silent_on_success,Capturing the second versions again with destination first,\
	  $(INFER_BIN) capture --reactive --project-root $(PROJECT_ROOT) -o $(@D) -- $(ORDER) do)
	$(QUIET)$(call silent_on_success,Capturing the second versions afresh,\
	  $(INFER_BIN) capture --project-root $(PROJECT_ROOT) -o infer-out-fresh -- $(ORDER) od)
	$(call check_stored,infer-out-od,owner-first)
	$(call check_stored,$(@D),destination-first)
	$(QUIET)$(call silent_on_success,Analyzing owner first,\
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o infer-out-od)
	$(QUIET)$(call silent_on_success,Analyzing the fresh capture,\
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o infer-out-fresh)
	$(QUIET)$(call silent_on_success,Analyzing destination first,\
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o $(@D))
	$(QUIET)$(INFER_BIN) report -q --results-dir infer-out-od $(INFERPRINT_OPTIONS) issues-od.txt
	$(QUIET)$(INFER_BIN) report -q --results-dir infer-out-fresh $(INFERPRINT_OPTIONS) \
	  issues-fresh.txt
	$(QUIET)$(call silent_on_success,Checking that owner first reports what the fresh capture does,\
	  diff issues-fresh.txt issues-od.txt)
