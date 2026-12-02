# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Both capture formats in one results directory, row by row: hello.c in Marshal and hello2.c in
# protobuf, and a function defined in a header captured from two translation units in different
# formats, in both orders and through --merge-capture. The analysis reports the issues of both
# files, the same row of the duplicated function is kept every way (check_mixed.py), every value
# survives the round trip, and the analysis database keeps Marshal when a file is recaptured.

TESTS_DIR = ../..

INFERPRINT_OPTIONS = --issues-tests
CLEAN_EXTRA += infer-out-* mixed.test *.o

include $(TESTS_DIR)/infer.make

CAPTURE = $(INFER_BIN) capture --project-root $(TESTS_DIR)
HELLO = ../codetoanalyze/hello.c ../codetoanalyze/hello2.c

infer-out$(TEST_SUFFIX)/report.json: $(CLANG_DEPS) $(HELLO) src/a.cpp src/b.cpp src/dup.h \
  check_mixed.py $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-reversed infer-out-a infer-out-b infer-out-merged
	$(QUIET)$(call silent_on_success,Capturing in both formats in $(TEST_REL_DIR),\
	  $(CAPTURE) --capture-format marshal -o $(@D) -- clang -c ../codetoanalyze/hello.c && \
	  $(CAPTURE) --capture-format protobuf --continue -o $(@D) -- clang -c ../codetoanalyze/hello2.c && \
	  $(CAPTURE) --capture-format marshal --continue -o $(@D) -- clang++ -c src/a.cpp && \
	  $(CAPTURE) --capture-format protobuf --continue -o $(@D) -- clang++ -c src/b.cpp && \
	  $(CAPTURE) --capture-format protobuf -o infer-out-reversed -- clang++ -c src/b.cpp && \
	  $(CAPTURE) --capture-format marshal --continue -o infer-out-reversed -- clang++ -c src/a.cpp && \
	  $(CAPTURE) --capture-format marshal -o infer-out-a -- clang++ -c src/a.cpp && \
	  $(CAPTURE) --capture-format protobuf -o infer-out-b -- clang++ -c src/b.cpp && \
	  $(CAPTURE) --merge-capture $(CURDIR)/infer-out-a --merge-capture $(CURDIR)/infer-out-b \
	    -o infer-out-merged)
	$(QUIET)$(call silent_on_success,Testing mixed capture formats in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --pulse-only -o $(@D))
	$(QUIET)python3 ./check_mixed.py $(INFER_BIN) "$(CAPTURE)" $(@D) infer-out-reversed infer-out-merged \
	  > mixed.test || (cat mixed.test >&2; exit 1)
