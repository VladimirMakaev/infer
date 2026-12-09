# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Golden test of the summary export: include after setting SOURCES, CLANG_OPTIONS and INFER_OPTIONS
# (and HEADERS, the headers the sources include). The expected output has one line per procedure,
# disjunct and obligation (summary_export_lines.py). The test also checks that both exports below
# are in canonical form (RFC 8785 plus a newline) and byte-identical to each other, so that the
# export does not depend on the order of Pulse's internal value ids.
#
# The expected outputs are those of an LP64 target (64-bit long and pointers: Linux and macOS on
# x86_64 and arm64), the width of `long` being part of the export; on any other target of Infer's
# clang the tests are skipped, with a message.

INFER_OUT = infer-out$(TEST_SUFFIX)
LINES = $(TESTS_DIR)/summary_export_lines.py

include $(TESTS_DIR)/base.make
include $(TESTS_DIR)/clang-base.make

# 1 when Infer's clang, with the target options of CLANG_OPTIONS, targets an LP64 platform, 0 when
# it targets another; anything else (the probe failed) fails the test
SUMMARY_EXPORT_LP64 ?= $(shell python3 $(LINES) lp64 $(CLANG_PREFIX)/bin/clang $(CLANG_OPTIONS) \
  || echo failed)

default: test

ifeq ($(SUMMARY_EXPORT_LP64),0)

.PHONY: test replace print analyze
test replace print analyze:
	@echo "Skipping the summary export in $(TEST_REL_DIR): its expected output is for LP64 targets" \
	  "and Infer's clang targets another"

else ifneq ($(SUMMARY_EXPORT_LP64),1)

.PHONY: test replace print analyze
test replace print analyze:
	@echo "The summary export test in $(TEST_REL_DIR) cannot tell whether Infer's clang targets" \
	  "an LP64 platform: $(SUMMARY_EXPORT_LP64)" >&2
	@exit 1

else

# CAPTURE, when set, replaces the one capture-and-analysis command (for units compiled with
# different flags)
ifeq ($(CAPTURE),)
$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing the summary export in $(TEST_REL_DIR),\
	  $(INFER_BIN) --results-dir $(@D) $(INFER_OPTIONS) -- clang $(CLANG_OPTIONS) $(SOURCES))
else
$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D)
	$(QUIET)$(call silent_on_success,Testing the summary export in $(TEST_REL_DIR),$(CAPTURE))
endif

# the same export with every raw value-id ordering reversed, then the export (the second overwrites
# the first's file, so one recipe makes both)
$(INFER_OUT)/summary-export.json: $(INFER_OUT)/report.json $(INFER_BIN)
	$(QUIET)$(REMOVE) $@ $(INFER_OUT)/summary-export.reversed.json
	$(QUIET)$(INFER_BIN) debug --results-dir $(INFER_OUT) --procedures --dump-json-summaries \
	  --summary-export-reverse-raw-order > /dev/null
	$(QUIET)mv $@ $(INFER_OUT)/summary-export.reversed.json
	$(QUIET)$(INFER_BIN) debug --results-dir $(INFER_OUT) --procedures --dump-json-summaries \
	  > /dev/null

# runs with every test, whether or not the exports were remade
.PHONY: wire_format
wire_format: $(INFER_OUT)/summary-export.json $(LINES)
	$(QUIET)python3 $(LINES) wire $< $(INFER_OUT)/summary-export.reversed.json > /dev/null

summary-export.exp.test$(TEST_SUFFIX): $(INFER_OUT)/summary-export.json $(LINES)
	$(QUIET)python3 $(LINES) lines $< > $@

.PHONY: analyze
analyze: $(INFER_OUT)/report.json

.PHONY: print
print: summary-export.exp.test$(TEST_SUFFIX)

# with SPEC_EXAMPLES set (to `check` or `write`), the test also checks that the specification's
# examples that come from this directory are its export's; `make replace` rewrites them only where
# SPEC_EXAMPLES is `write`, so that one directory owns the file
SPEC = $(TESTS_DIR)/../../website/docs/summary-export.md

.PHONY: spec_examples
spec_examples: $(INFER_OUT)/summary-export.json $(LINES)
ifneq ($(SPEC_EXAMPLES),)
	$(QUIET)python3 $(LINES) doc $< $(SPEC) $(TEST_REL_DIR)
endif

# with HIDDEN_OPTION set, the test also checks that the help does not show the test option
.PHONY: hidden_option
hidden_option:
ifneq ($(HIDDEN_OPTION),)
	$(QUIET)for help in "" "debug"; do \
	  out=help$$help.exp.test$(TEST_SUFFIX); \
	  $(INFER_BIN) $$help --help-scrubbed --help-format=plain > $$out || \
	    { echo "infer $$help --help failed" >&2; exit 1; }; \
	  grep -Fq -e '--results-dir' $$out || \
	    { echo "infer $$help --help printed no options" >&2; exit 1; }; \
	  if grep -Fq -e '$(HIDDEN_OPTION)' $$out; then \
	    echo "infer $$help --help shows $(HIDDEN_OPTION)" >&2; exit 1; fi; \
	done
endif

# with LINES_SELFTEST set, the test also runs the self-test of summary_export_lines.py
.PHONY: lines_selftest
lines_selftest:
ifneq ($(LINES_SELFTEST),)
	$(QUIET)python3 $(LINES) selftest > /dev/null
endif

.PHONY: test
test: summary-export.exp.test$(TEST_SUFFIX) wire_format spec_examples hidden_option lines_selftest
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/summary-export.exp,$(TEST_REL_DIR)/summary-export.exp.test$(TEST_SUFFIX))

.PHONY: replace
replace: summary-export.exp.test$(TEST_SUFFIX)
	cp $< summary-export.exp
ifeq ($(SPEC_EXAMPLES),write)
	python3 $(LINES) doc $(INFER_OUT)/summary-export.json $(SPEC) $(TEST_REL_DIR) --write
else ifeq ($(SPEC_EXAMPLES),check)
	python3 $(LINES) doc $(INFER_OUT)/summary-export.json $(SPEC) $(TEST_REL_DIR) || \
	  { echo "update the example in $(SPEC) by hand" >&2; exit 1; }
endif

endif

.PHONY: clean
clean:
	$(REMOVE_DIR) summary-export.exp.test$(TEST_SUFFIX) $(INFER_OUT) help*.exp.test$(TEST_SUFFIX) \
	  $(foreach source,$(SOURCES),$(basename $(source)).o)
