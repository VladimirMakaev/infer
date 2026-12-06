# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Golden test of the manifest witnesses that Pulse keeps beside its summaries: include after
# clang.make. witnesses.exp has one line per Pulse summary (pulse_witness_lines.py): its disjuncts,
# its error disjuncts, its witnesses, and the manifest issues of report.json that have neither.

WITNESS_LINES = $(TESTS_DIR)/pulse_witness_lines.py

# after issues.exp.test, so that `infer debug` does not run beside `infer report`
$(INFER_OUT)/summaries.json: $(INFER_OUT)/report.json $(INFER_BIN) issues.exp.test$(TEST_SUFFIX)
	$(QUIET)$(INFER_BIN) debug --results-dir $(INFER_OUT) --procedures \
	  --procedures-summary-json --select all > $@

witnesses.exp.test$(TEST_SUFFIX): $(INFER_OUT)/summaries.json $(WITNESS_LINES)
	$(QUIET)python3 $(WITNESS_LINES) $< $(INFER_OUT)/report.json > $@

test: witnesses-test

.PHONY: witnesses-test
witnesses-test: witnesses.exp.test$(TEST_SUFFIX)
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/witnesses.exp,$(TEST_REL_DIR)/witnesses.exp.test$(TEST_SUFFIX))

replace: witnesses-replace

.PHONY: witnesses-replace
witnesses-replace: witnesses.exp.test$(TEST_SUFFIX)
	cp $< witnesses.exp

clean: witnesses-clean

.PHONY: witnesses-clean
witnesses-clean:
	$(REMOVE) witnesses.exp.test$(TEST_SUFFIX)
