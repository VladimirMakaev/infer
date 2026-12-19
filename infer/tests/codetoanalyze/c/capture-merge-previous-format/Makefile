# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# Results of another format must not be mixed with this build's. Given to --merge-capture,
# --merge-summaries, debug --extract-capture-from or debug --complete-capture-from, they must make
# the command fail and leave none of their rows in the results directory, instead of being copied
# in and later read with the wrong type or names. check_merge_refused.py merges the capture of
# merged.c as it is (the control, whose result is analyzed below) and copies it, its summaries and
# a --genrule-mode capture of merged.c in older formats (see the script) through each of those
# paths.
# Before that, check_long_path.py merges and extracts a copy of the capture whose capture.db path
# is too long for SQLite, which must work and leave the copy as it was.

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = merged.c
CLEAN_EXTRA = infer-out-capture infer-out-refused infer-out-long-path infer-out-version \
  infer-out-version-tenv infer-out-genrule infer-out-files.index infer-out-extracted \
  infer-out-completed infer-out-summaries infer-out-merged-summaries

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
	$(QUIET)$(call silent_on_success,Copying the capture as it is and in older formats,\
	  python3 ./check_merge_refused.py --infer $(INFER_BIN) --project-root $(TESTS_DIR) \
	    --capture infer-out-capture --control $(@D) --refused infer-out-refused \
	    --source $(SOURCES))
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS))
