# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The protobuf rows of a capture: the analysis reports from them what it reports from the default
# format; every row capture wrote passes the reader's checks and survives a round trip; string
# literals that are not UTF-8 or hold a NUL byte are stored byte for byte in fields a standard
# protobuf reader accepts; and the reader dies, naming the problem, on rows that are malformed
# inside a oneof or a nested message (check_rows.py).

TESTS_DIR = ../..

CLANG_OPTIONS = -c
INFER_OPTIONS = --project-root $(TESTS_DIR) --capture-format protobuf
INFERPRINT_OPTIONS = --issues-tests

SOURCES = strings.c

CLEAN_EXTRA += roundtrip.test rows.test rows-work

include $(TESTS_DIR)/clang.make

issues.exp.test$(TEST_SUFFIX): roundtrip.test rows.test

# fails if any value does not survive the round trip, if none was checked, or if one is not protobuf
roundtrip.test: $(INFER_OUT)/report.json
	$(QUIET)$(INFER_BIN) debug --results-dir $(INFER_OUT) --capture-roundtrip > $@
	$(QUIET)awk '/^CAPTURE ROUNDTRIP:/ { found = 1; if ($$3 == 0 || $$3 != $$6) bad = 1 } \
	  END { exit !(found && !bad) }' $@ || \
	  (printf 'not every captured value is protobuf: %s\n' "$$(cat $@)" >&2; exit 1)

rows.test: $(INFER_OUT)/report.json check_rows.py
	$(QUIET)$(REMOVE_DIR) rows-work && mkdir rows-work
	$(QUIET)python3 ./check_rows.py $(INFER_BIN) $(INFER_OUT) $(ROOT_DIR)/infer/src/captureproto \
	  rows-work > $@ || (cat $@ >&2; exit 1)
