# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Same-named locals that share the coordinates of a macro expansion get ranked names. The names of
# a header's locals must not depend on the translation unit that includes the header, nor on how it
# uses a default argument of the header (a global initializer in tu_a, a function in tu_b): capture
# and analyze each unit alone, compare the serialized names and reports, then analyze both units.

TESTS_DIR = ../..

INFERPRINT_OPTIONS = --issues-tests
ANALYZE_OPTIONS = --pulse-only --debug-exceptions --no-pulse-force-continue -j 1
INFER_OPTIONS = $(ANALYZE_OPTIONS) --project-root .
CLANG_OPTIONS = -x c++ -std=c++17
SOURCES = shared.h tu_a.cpp tu_b.cpp check_names.py
CLEAN_EXTRA = infer-out-a infer-out-b names.exp.test *.o

include $(TESTS_DIR)/infer.make

infer-out/report.json: $(INFER_BIN) $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-a infer-out-b
	$(QUIET)$(call silent_on_success,Capturing tu_a.cpp in $(TEST_REL_DIR),\
	  $(INFER_BIN) capture --project-root . -o infer-out-a -- clang $(CLANG_OPTIONS) -c tu_a.cpp)
	$(QUIET)$(call silent_on_success,Analyzing tu_a.cpp alone in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze $(ANALYZE_OPTIONS) -o infer-out-a)
	$(QUIET)$(call silent_on_success,Capturing tu_b.cpp in $(TEST_REL_DIR),\
	  $(INFER_BIN) capture --project-root . -o infer-out-b -- clang $(CLANG_OPTIONS) -c tu_b.cpp)
	$(QUIET)$(call silent_on_success,Analyzing tu_b.cpp alone in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze $(ANALYZE_OPTIONS) -o infer-out-b)
	$(QUIET)python3 check_names.py infer-out-a infer-out-b > names.exp.test
	$(QUIET)$(call silent_on_success,Analyzing both units in $(TEST_REL_DIR),\
	  $(INFER_BIN) $(INFER_OPTIONS) -- clang $(CLANG_OPTIONS) -c tu_a.cpp tu_b.cpp)

test: test_names

.PHONY: test_names
test_names: issues.exp.test
	$(QUIET)$(call check_no_diff,names.exp,names.exp.test)

replace: replace_names

.PHONY: replace_names
replace_names: issues.exp.test
	cp names.exp.test names.exp
