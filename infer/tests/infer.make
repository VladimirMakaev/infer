# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

INFER_OUT ?= infer-out$(TEST_SUFFIX)

include $(TESTS_DIR)/base.make

default: test

issues.exp.test$(TEST_SUFFIX): $(INFER_OUT)/report.json $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(INFER_BIN) report -q --results-dir $(<D) \
	   $(INFERPRINT_OPTIONS) $@

.PHONY: analyze
analyze: $(INFER_OUT)/report.json

.PHONY: print
print: issues.exp.test$(TEST_SUFFIX)

.PHONY: test
test: issues.exp.test$(TEST_SUFFIX)
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp$(TEST_RESULT_SUFFIX),$(TEST_REL_DIR)/issues.exp.test$(TEST_SUFFIX))
	$(QUIET)$(call check_no_duplicates,$(INFER_OUT)/duplicates.txt)

.PHONY: replace
replace: issues.exp.test$(TEST_SUFFIX)
	cp $< issues.exp$(TEST_RESULT_SUFFIX)
	$(QUIET)$(call check_no_duplicates,$(INFER_OUT)/duplicates.txt)

# Textual round trip, see textual_roundtrip.py: the suite's own infer command runs again with
# --store-textual, its capture is exported to Textual and captured again with the suite's
# options, and the result must have the same issues as issues.exp and the same summaries as the
# native run. Suites known to fail are listed in $(TEXTUAL_ROUNDTRIP_EXPECTED_FAILURES), a list
# that may only shrink; the procedures listed in $(TEXTUAL_ROUNDTRIP_IDENTICAL) must keep an exact
# round trip, also in a suite that is an expected failure, a list that may only grow.
TEXTUAL_ROUNDTRIP_EXPECTED_FAILURES = $(TESTS_DIR)/textual-roundtrip-expected-failures
TEXTUAL_ROUNDTRIP_IDENTICAL = $(TESTS_DIR)/textual-identical.list
TEXTUAL_ROUNDTRIP_SUITE = $(patsubst codetoanalyze/%,%,$(TEST_REL_DIR))$(TEST_SUFFIX)
TEXTUAL_ROUNDTRIP_OUT = infer-out$(TEST_SUFFIX)-textual
# options the suite's own infer command passes outside of INFER_OPTIONS
TEXTUAL_ROUNDTRIP_INFER_OPTIONS ?=

# the round-trip suites this directory runs, one per line (here: itself)
.PHONY: textual_roundtrip_suites
textual_roundtrip_suites:
	@echo $(TEXTUAL_ROUNDTRIP_SUITE)

.PHONY: textual_roundtrip_test
textual_roundtrip_test:
	$(QUIET)$(REMOVE_DIR) $(TEXTUAL_ROUNDTRIP_OUT)-native
	$(QUIET)status=0; \
	$(MAKE) TEST_SUFFIX=$(TEST_SUFFIX)-textual-native \
	  INFER_ARGS="$${INFER_ARGS:+$$INFER_ARGS^}--store-textual" \
	  $(TEXTUAL_ROUNDTRIP_OUT)-native/report.json > $(TEXTUAL_ROUNDTRIP_OUT)-native.log 2>&1 \
	  || status=$$?; \
	python3 $(TESTS_DIR)/textual_roundtrip.py run --infer $(INFER_BIN) \
	  --suite $(TEXTUAL_ROUNDTRIP_SUITE) --expected $(TEXTUAL_ROUNDTRIP_EXPECTED_FAILURES) \
	  --identical $(TEXTUAL_ROUNDTRIP_IDENTICAL) \
	  --native-dir $(TEXTUAL_ROUNDTRIP_OUT)-native --native-status $$status \
	  --native-log $(TEXTUAL_ROUNDTRIP_OUT)-native.log \
	  --export-dir $(TEXTUAL_ROUNDTRIP_OUT)-export --out $(TEXTUAL_ROUNDTRIP_OUT) \
	  --issues-exp issues.exp$(TEST_RESULT_SUFFIX) \
	  --issues-test issues.exp.test$(TEST_SUFFIX)-textual \
	  --infer-options $(TEXTUAL_ROUNDTRIP_INFER_OPTIONS) $(INFER_OPTIONS) \
	  --report-options $(INFERPRINT_OPTIONS)

.PHONY: clean
clean:
	$(REMOVE_DIR) codetoanalyze com issues.exp.test$(TEST_SUFFIX) $(CLEAN_EXTRA)
	$(REMOVE_DIR) $(TEXTUAL_ROUNDTRIP_OUT) $(TEXTUAL_ROUNDTRIP_OUT)-native \
	  $(TEXTUAL_ROUNDTRIP_OUT)-export $(TEXTUAL_ROUNDTRIP_OUT)-native.log \
	  issues.exp.test$(TEST_SUFFIX)-textual
ifneq ($(INFER_OUT),.)
	$(REMOVE_DIR) $(INFER_OUT)
endif
