# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# A file captured twice in the same capture, as when a build compiles it twice, has its type
# environment and list of procedures merged with the ones stored for it before. Each pass here
# compiles the files with a macro of its own, under the same limit; what each pass records fits,
# the merge of both does not. Neither merge may be stored empty: the list of procedures the file
# has is kept, and the type environment of the second pass is stored.

CLANG_OPTIONS = -c
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)
INFER_OPTIONS_STORE = --sqlite-max-blob-size 100000 --Xclang -DFIRST_PASS
INFER_OPTIONS_RECAPTURE = --continue --sqlite-max-blob-size 100000 --Xclang -DSECOND_PASS

INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.c)

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR)$(TEST_SUB_TITLE),\
	  $(INFER_BIN) capture --results-dir $(@D) \
	    $(INFER_OPTIONS) $(INFER_OPTIONS_STORE) -- \
	    clang $(CLANG_OPTIONS) $(SOURCES) && \
	  $(INFER_BIN) --results-dir $(@D) --dump-duplicate-symbols \
	    $(INFER_OPTIONS) $(INFER_OPTIONS_RECAPTURE) -- \
	    clang $(CLANG_OPTIONS) $(SOURCES))
