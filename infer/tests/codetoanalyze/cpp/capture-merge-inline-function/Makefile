# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# The shared_ functions of shared.h are defined in one.cpp and in two.cpp, and the capture keeps
# one row per procedure. Capturing the two files together and merging captures of each file with
# --merge-capture must keep the same rows, whatever the order. The files captured together are
# captured one after the other (--jobs 1), so that each order stores the rows in that order.
# check_kept_row.py makes the merges, each into an infer-out-merged* directory of its own, and
# compares the rows; the analysis below runs on the capture of one.cpp then two.cpp.

CLANG_OPTIONS = -x c++ -std=c++17 -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = one.cpp two.cpp
HEADERS = shared.h
CLEAN_EXTRA = infer-out-one infer-out-two infer-out-one-later infer-out-reversed \
  infer-out-merged infer-out-merged-reversed infer-out-merged-later

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

# Each results directory is named literally, never taken from a variable such as INFER_OUT, which
# can name any directory: a capture first deletes what its results directory holds.
infer-out/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig \
    $(MAKEFILE_LIST) check_kept_row.py
	$(QUIET)$(call silent_on_success,Capturing one.cpp,\
	  $(INFER_BIN) capture --results-dir infer-out-one $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) one.cpp)
	$(QUIET)$(call silent_on_success,Capturing two.cpp,\
	  $(INFER_BIN) capture --results-dir infer-out-two $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) two.cpp)
	$(QUIET)$(call silent_on_success,Capturing one.cpp again after two.cpp,\
	  $(INFER_BIN) capture --results-dir infer-out-one-later $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) one.cpp)
	$(QUIET)$(call silent_on_success,Capturing one.cpp then two.cpp,\
	  $(INFER_BIN) capture --jobs 1 --results-dir infer-out $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) one.cpp two.cpp)
	$(QUIET)$(call silent_on_success,Capturing two.cpp then one.cpp,\
	  $(INFER_BIN) capture --jobs 1 --results-dir infer-out-reversed $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) two.cpp one.cpp)
	$(QUIET)$(call silent_on_success,Merging the captures of each file and comparing the rows,\
	  python3 ./check_kept_row.py --infer $(INFER_BIN) --project-root $(TESTS_DIR) \
	    --one infer-out-one --two infer-out-two --one-later infer-out-one-later \
	    --together infer-out --reversed infer-out-reversed \
	    --merged infer-out-merged --merged-reversed infer-out-merged-reversed \
	    --merged-later infer-out-merged-later)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --results-dir infer-out $(INFER_OPTIONS))
