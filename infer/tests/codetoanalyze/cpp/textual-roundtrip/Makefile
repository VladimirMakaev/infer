# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# The round trip of a C++ capture through Textual: capture natively, skipping the headers under
# lib/ as production captures skip the toolchain's headers, export the capture to Textual, read
# the export back and analyze it with Pulse. The issues are those of the capture read back, so a
# type the export misses shows up as a lost issue.
CLANG_OPTIONS = -x c++ -std=c++17 -c
NATIVE_OUT = infer-out-native
EXPORT_DIR = export-out
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR) --no-pulse-force-continue
INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line_offset,bug_type,bucket,severity,bug_trace \
  --issues-tests

SOURCES = $(sort $(wildcard *.cpp))
HEADERS = $(wildcard lib/*.h)
CLEAN_EXTRA += $(NATIVE_OUT) $(EXPORT_DIR) $(foreach source,$(SOURCES),$(basename $(source)).o)

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

$(INFER_OUT)/report.json: $(CLANG_DEPS) $(SOURCES) $(HEADERS) $(TESTS_DIR)/.inferconfig $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing the infer/clang Textual round trip in $(TEST_REL_DIR),\
	  $(REMOVE_DIR) $(NATIVE_OUT) $(EXPORT_DIR) $(@D) && \
	  $(INFER_BIN) capture --results-dir $(NATIVE_OUT) --dump-duplicate-symbols --store-textual \
	    --project-root $(TESTS_DIR) --skip-translation-headers $(TEST_REL_DIR)/lib/ -- \
	    clang $(CLANG_OPTIONS) $(SOURCES) && \
	  $(INFER_BIN) debug --results-dir $(NATIVE_OUT) --export-textual $(EXPORT_DIR) && \
	  $(INFER_BIN) capture --results-dir $(@D) --keep-going \
	    $$(for sil in $(EXPORT_DIR)/*.sil; do printf -- '--capture-textual %s ' "$$sil"; done) && \
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS) && \
	  cp $(NATIVE_OUT)/duplicates.txt $(@D)/duplicates.txt)
