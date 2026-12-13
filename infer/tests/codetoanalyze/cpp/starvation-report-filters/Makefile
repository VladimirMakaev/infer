# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

ANALYZER = checkers
# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(ROOT_DIR) -isystem$(CLANG_INCLUDES)/c++/v1/ -c

# every file is analyzed, and the reports of pool.cpp and of the file that contains the marker are
# filtered out when the results are written: a deadlock that a callee there would report is
# reported by its caller in users.cpp
INFER_OPTIONS = --starvation-only --project-root $(TESTS_DIR) \
  --report-block-list-path-regex '.*/starvation-report-filters/pool.cpp' \
  --report-block-list-files-containing 'REPORT-FILTER-MARKER'

INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line_offset,bug_type,bucket,severity,bug_trace,qualifier \
  --issues-tests

SOURCES = $(wildcard *.cpp)

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
