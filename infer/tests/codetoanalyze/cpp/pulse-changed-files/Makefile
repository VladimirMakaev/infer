# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# Only copy_site.cpp is listed as changed, so the rest of the capture is analysed only on demand.
# A copy site consults the move operation of the type it copies, which is defined in
# move_operation.cpp: that analysis must still happen, and its reports with it.
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c
INFER_OPTIONS = \
  --pulse-only --debug-exceptions --no-pulse-force-continue --project-root $(TESTS_DIR) \
  --pulse-report-issues-for-tests --changed-files-index changed_files.txt
INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line_offset,bug_type,bucket,severity,bug_trace,autofix \
  --issues-tests

SOURCES = $(wildcard *.cpp)
HEADERS = $(wildcard *.h)

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
