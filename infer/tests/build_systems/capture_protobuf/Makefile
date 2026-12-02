# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Capture in the protobuf format: the analysis reads it and reports what it reports from the
# default format (same issues as clang_multiple_files), and every stored value is protobuf and
# survives a round trip.

TESTS_DIR = ../..

CLANG_OPTIONS = -c
INFER_OPTIONS = --project-root ../codetoanalyze --capture-format protobuf
INFERPRINT_OPTIONS = --issues-tests

SOURCES = ../codetoanalyze/hello.c ../codetoanalyze/hello2.c

CLEAN_EXTRA += roundtrip.test

include $(TESTS_DIR)/clang.make

issues.exp.test$(TEST_SUFFIX): roundtrip.test

# fails if any value does not survive the round trip, if none was checked, or if one is not protobuf
roundtrip.test: $(INFER_OUT)/report.json
	$(QUIET)$(INFER_BIN) debug --results-dir $(INFER_OUT) --capture-roundtrip > $@
	$(QUIET)awk '/^CAPTURE ROUNDTRIP:/ { found = 1; if ($$3 == 0 || $$3 != $$6) bad = 1 } \
	  END { exit !(found && !bad) }' $@ || \
	  (printf 'not every captured value is protobuf: %s\n' "$$(cat $@)" >&2; exit 1)
