# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

# Two runs share one results directory. Run 2 edits only what decides whether an empty constructor
# can be a guard, so that no instruction of a constructor or of its callers changes: the
# out-of-line definitions in actions.cpp switch between {} and {;}, and quiet.h moves a data
# member between two classes. The changed-files index lists the recaptured units, not quiet.h.
# Each edit goes both ways (forward_*: reported after it, reverse_*: no longer reported). The
# final report must be that of an analysis from scratch.
INFER_OPTIONS = --liveness-only
INCREMENTAL_OPTIONS = --incremental-analysis --changed-files-index changed_files.txt
INFERPRINT_OPTIONS = --issues-tests
UNITS = src/actions.cpp src/callers.cpp src/quiet_users.cpp
SOURCES = $(wildcard src_run*/*.cpp src_run*/*.h)
CLEAN_EXTRA += src *.o run*.log

include $(TESTS_DIR)/infer.make

infer-out/report.json: $(CLANG_DEPS) $(SOURCES) changed_files.txt $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) src $(@D)
	$(QUIET)$(MKDIR_P) src
	$(QUIET)$(COPY) src_run1/* src/
	$(QUIET)$(call silent_on_success,Testing incremental guard constructors: run 1/2,\
	  $(INFER_BIN) -o $(@D) $(INFER_OPTIONS) -- clang++ -std=c++14 -c $(UNITS))
	$(QUIET)$(COPY) src_run2/* src/
	$(QUIET)$(INFER_BIN) -o $(@D) $(INFER_OPTIONS) $(INCREMENTAL_OPTIONS) \
	  -- clang++ -std=c++14 -c $(UNITS) > run2.log 2>&1
