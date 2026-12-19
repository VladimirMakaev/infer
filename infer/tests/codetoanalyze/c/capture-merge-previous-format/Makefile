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
# between the two formats of capture.db.
# Before that, check_long_path.py merges and extracts copies of the capture, and merges summaries
# of its analysis, at database paths just below and above the length Infer leaves to SQLite and
# from long relative paths, which must read the right copies and leave them as they were.

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = merged.c
CLEAN_EXTRA = infer-out-capture infer-out-refused infer-out-long-path

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST) \
    check_merge_refused.py check_long_path.py
	$(QUIET)$(call silent_on_success,Capturing $(SOURCES),\
	  $(INFER_BIN) capture --results-dir infer-out-capture $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) $(SOURCES))
	$(QUIET)$(call silent_on_success,Merging and extracting the capture at a long path,\
	  python3 ./check_long_path.py --infer $(INFER_BIN) --project-root $(TESTS_DIR) \
	    --capture infer-out-capture --work infer-out-long-path --source $(SOURCES))
	$(QUIET)$(call silent_on_success,Merging the capture as it is and in the previous format,\
	  python3 ./check_merge_refused.py --infer $(INFER_BIN) --project-root $(TESTS_DIR) \
	    --capture infer-out-capture --control $(@D) --refused infer-out-refused)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS))
