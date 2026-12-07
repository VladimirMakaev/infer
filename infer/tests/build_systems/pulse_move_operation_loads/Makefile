# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..
ROOT_DIR = $(TESTS_DIR)/../..

include $(ROOT_DIR)/Makefile.config
include $(TESTS_DIR)/base.make

# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c
INFER_OPTIONS = --pulse-only --project-root $(TESTS_DIR)

SOURCES = move_operations.cpp
PROCEDURES = copy_into_parameter_bad copy_assignment_bad

default: test

infer-out/report.json: $(CLANG_DEPS) $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(INFER_BIN) --results-dir $(@D) $(INFER_OPTIONS) -- clang $(CLANG_OPTIONS) $(SOURCES)

# the procedures each test procedure depends on: the summaries it loads, and the other procedures
# whose attributes it reads
loads.exp.test: infer-out/report.json
	$(QUIET)for p in $(PROCEDURES); do \
	  echo "# $$p"; \
	  $(INFER_BIN) debug --results-dir infer-out --procedures --procedures-summary \
	    --procedures-filter "$$p" > $@.$$p; \
	  for field in summary_loads other_proc_names; do \
	    echo "$$field:"; \
	    sed -n "s/^$$field= *//p" $@.$$p | tr ',' '\n' | sed -e 's/^ *//' -e '/^$$/d' | LC_ALL=C sort; \
	  done; \
	  $(REMOVE) $@.$$p; \
	done > $@

.PHONY: test
test: loads.exp.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/loads.exp,$(TEST_REL_DIR)/loads.exp.test)

.PHONY: replace
replace: loads.exp.test
	cp $< loads.exp

.PHONY: clean
clean:
	$(REMOVE_DIR) infer-out loads.exp.test
