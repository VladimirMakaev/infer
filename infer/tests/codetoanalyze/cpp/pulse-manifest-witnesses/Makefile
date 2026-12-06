# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# use our own clang's standard library so that the tests are uniform across distributions
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c
# issues are filtered, as by default (--debug-exceptions would turn filtering off): a disabled issue
# type is not reported, nor is a suppressed issue, and neither gets a witness
INFER_OPTIONS = --pulse-only --debug-exceptions --filtering --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.cpp)

include $(TESTS_DIR)/clang.make
include $(TESTS_DIR)/pulse-witnesses.make
