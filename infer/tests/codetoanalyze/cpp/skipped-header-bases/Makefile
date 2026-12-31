# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The records of a header the capture skips reach a file's type environment only when translated
# code names their types. A record's fields include its bases' fields under the bases' names, so
# the bases must be there too when translated code writes those fields through the record's field
# list. tenv.exp lists, per source file, the records of lib/skipped.h and lib/repeated.h with an
# entry of their own; issues.exp the Pulse reports. Whether a delete releases the storage of an
# object cannot be read from such records: the frontend decides it at each delete-expression when
# the declarations tell. The sources are captured with POOL defined, then repeated_capture.cpp
# again without it, into the same results directory.

TESTS_DIR = ../../..

CLANG_OPTIONS = -x c++ -std=c++17 -c
INFER_OPTIONS = --pulse-only --skip-translation-headers lib/ --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = value_init.cpp direct_base.cpp visitor_base.cpp callee_delete.cpp \
  template_collision.cpp repeated_capture.cpp layout_collision.cpp virtual_delete.cpp \
  global_delete.cpp empty_bases.cpp
HEADERS = lib/skipped.h lib/repeated.h lib/collision.h lib/remote.h
CLEAN_EXTRA = tenv.exp.test $(SOURCES:.cpp=.o)

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig \
    $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Capturing $(TEST_REL_DIR) with POOL defined,\
	  $(INFER_BIN) capture --results-dir $(@D) $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) -DPOOL $(SOURCES))
	$(QUIET)$(call silent_on_success,Capturing repeated_capture.cpp again without POOL,\
	  $(INFER_BIN) capture --continue --results-dir $(@D) $(INFER_OPTIONS) -- \
	    clang $(CLANG_OPTIONS) repeated_capture.cpp)
	$(QUIET)$(call silent_on_success,Testing infer/clang in $(TEST_REL_DIR),\
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS))

tenv.exp.test: $(INFER_OUT)/report.json tenv_records.awk
	$(QUIET)$(INFER_BIN) debug --results-dir $(INFER_OUT) \
	  --source-files --source-files-type-environment > $@.raw && \
	awk -f tenv_records.awk $@.raw | LC_ALL=C sort > $@ && $(REMOVE) $@.raw

.PHONY: test-tenv
test-tenv: tenv.exp.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/tenv.exp,$(TEST_REL_DIR)/tenv.exp.test)

.PHONY: replace-tenv
replace-tenv: tenv.exp.test
	cp $< tenv.exp

test: test-tenv
replace: replace-tenv
