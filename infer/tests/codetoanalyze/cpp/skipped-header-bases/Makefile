# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The records of a header the capture skips reach a file's type environment only when a translated
# type names them. A record's fields include its bases' fields under the bases' names, so its bases
# must be there too, even when nothing names them. tenv.exp lists, per source file, the records of
# lib/skipped.h with an entry of their own; issues.exp the Pulse reports. cost_check.py bounds the
# capture cost of a base whose own methods name the records derived from it.

TESTS_DIR = ../../..

CLANG_OPTIONS = -x c++ -std=c++17 -c
INFER_OPTIONS = --pulse-only --skip-translation-headers lib/ --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = value_init.cpp direct_base.cpp visitor_base.cpp
HEADERS = lib/skipped.h
CLEAN_EXTRA = tenv.exp.test cost.exp.test cost_control.o cost_visitor.o

include $(TESTS_DIR)/clang.make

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

.PHONY: test-cost
test-cost: cost_check.py cost_visitor.cpp cost_control.cpp lib/cost_records.h $(CLANG_DEPS)
	$(QUIET)python3 cost_check.py --infer $(INFER_BIN) --out cost.exp.test

test: test-tenv test-cost
replace: replace-tenv
