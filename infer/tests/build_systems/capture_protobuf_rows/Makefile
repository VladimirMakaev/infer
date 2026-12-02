# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The protobuf rows of a capture (the test configuration captures in protobuf): string
# literals that are not UTF-8 or hold a NUL byte are stored byte for byte in fields a standard
# protobuf reader accepts; and the reader dies, naming the problem, on rows that are malformed
# inside a oneof or a nested message (check_rows.py).

TESTS_DIR = ../..

CLANG_OPTIONS = -c
INFER_OPTIONS = --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = strings.c

CLEAN_EXTRA += rows.test rows-work

include $(TESTS_DIR)/clang.make

issues.exp.test$(TEST_SUFFIX): rows.test

rows.test: $(INFER_OUT)/report.json check_rows.py
	$(QUIET)$(REMOVE_DIR) rows-work && mkdir rows-work
	$(QUIET)python3 ./check_rows.py $(INFER_BIN) $(INFER_OUT) $(ROOT_DIR)/infer/src/captureproto \
	  rows-work > $@ || (cat $@ >&2; exit 1)
