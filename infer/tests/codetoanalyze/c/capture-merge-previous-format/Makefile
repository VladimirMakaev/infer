# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# A capture made by the build before capture.db's target column became target_v2 must not be
# merged by this one. Given to --merge-capture it must make the merge fail and leave none of its
# rows in the merged capture.db, instead of being copied in and later read with the wrong type.
# check_merge_refused.py merges the capture of merged.c once as it is (the control, whose result
# is analyzed below) and once after renaming the column back, which is the only difference
# between the two formats of capture.db. It also checks that a capture whose procedures have an
# older layout is neither merged nor analyzed again, and that a capture in procedure format 2
# (before procedures.weak_definition) is refused, merged, extracted or completed from, with the
# message that asks for a new capture, as are analysis results of that format by --merge-summaries.

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = merged.c
CLEAN_EXTRA = infer-out-capture infer-out-capture-old-layout infer-out-capture-format-2 \
  infer-out-capture-old-run-state infer-out-refused infer-out-extracted infer-out-extract.index \
  infer-out-capture-to-complete infer-out-capture-analyzed infer-out-capture-analyzed-format-2

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST) \
    check_merge_refused.py
	$(QUIET)$(call silent_on_success,Capturing $(SOURCES),\
	  $(INFER_BIN) capture --results-dir infer-out-capture $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) $(SOURCES))
	$(QUIET)$(call silent_on_success,Merging the capture as it is and in the previous format,\
	  python3 ./check_merge_refused.py --infer $(INFER_BIN) --project-root $(TESTS_DIR) \
	    --capture infer-out-capture --control $(@D) --refused infer-out-refused)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS))
