# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

CLANG_OPTIONS = -x c++ -std=c++17 -c
# no --debug-exceptions: the reports go through the default filtering, which also merges issues
# that differ only by their procedure, such as two instantiations of one template
INFER_OPTIONS = --pulse-only --project-root $(TESTS_DIR)
INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line,column,bug_type,qualifier,bug_trace,hash --issues-tests

SOURCES = $(wildcard *.cpp)

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
