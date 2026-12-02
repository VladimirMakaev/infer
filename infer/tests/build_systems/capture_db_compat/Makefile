# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Capture databases over several runs (check_compat.py): captures added with --continue; a function
# defined in a header and captured from two translation units keeps the same row whatever the order
# and through --merge-capture; a results directory of another format is refused when opened and when
# merged; and the procedures rows the analysis writes are protobuf and survive the round trip.

TESTS_DIR = ../..

INFERPRINT_OPTIONS = --issues-tests
CLEAN_EXTRA += infer-out-* compat.test *.o

include $(TESTS_DIR)/infer.make

CAPTURE = $(INFER_BIN) capture --project-root $(TESTS_DIR)

infer-out$(TEST_SUFFIX)/report.json: $(CLANG_DEPS) ../codetoanalyze/hello.c ../codetoanalyze/hello2.c \
  src/a.cpp src/b.cpp src/dup.h check_compat.py $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-reversed infer-out-a infer-out-b infer-out-merged infer-out-old
	$(QUIET)$(call silent_on_success,Capturing in $(TEST_REL_DIR),\
	  $(CAPTURE) -o $(@D) -- clang -c ../codetoanalyze/hello.c && \
	  $(CAPTURE) --continue -o $(@D) -- clang -c ../codetoanalyze/hello2.c && \
	  $(CAPTURE) --continue -o $(@D) -- clang++ -c src/a.cpp && \
	  $(CAPTURE) --continue -o $(@D) -- clang++ -c src/b.cpp && \
	  $(CAPTURE) -o infer-out-reversed -- clang++ -c src/b.cpp && \
	  $(CAPTURE) --continue -o infer-out-reversed -- clang++ -c src/a.cpp && \
	  $(CAPTURE) -o infer-out-a -- clang++ -c src/a.cpp && \
	  $(CAPTURE) -o infer-out-b -- clang++ -c src/b.cpp && \
	  $(CAPTURE) --merge-capture $(CURDIR)/infer-out-a --merge-capture $(CURDIR)/infer-out-b \
	    -o infer-out-merged)
	$(QUIET)$(call silent_on_success,Testing capture databases in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --project-root $(TESTS_DIR) --pulse-only -o $(@D))
	$(QUIET)python3 ./check_compat.py $(INFER_BIN) "$(CAPTURE)" $(@D) infer-out-reversed infer-out-merged \
	  > compat.test || (cat compat.test >&2; exit 1)
