# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# While capture has two formats, every test captures in protobuf and checks both codecs on every
# value it stores (--capture-check-codec), through the .inferconfig files of the test tree. This
# test fails if one of them does not say so, or if a capture made with the test configuration
# stores anything but protobuf; and the analysis reports the same issues as clang_multiple_files.

TESTS_DIR = ../..

CLANG_OPTIONS = -c
INFER_OPTIONS = --project-root ../codetoanalyze
INFERPRINT_OPTIONS = --issues-tests

SOURCES = ../codetoanalyze/hello.c ../codetoanalyze/hello2.c

CLEAN_EXTRA += config.test

include $(TESTS_DIR)/clang.make

issues.exp.test$(TEST_SUFFIX): config.test

config.test: $(INFER_OUT)/report.json check_test_config.py
	$(QUIET)python3 ./check_test_config.py $(INFER_BIN) $(INFER_OUT) $(TESTS_DIR) > $@ || \
	  (cat $@ >&2; exit 1)
