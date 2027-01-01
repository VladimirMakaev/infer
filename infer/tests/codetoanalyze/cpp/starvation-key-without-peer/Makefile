# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# ../starvation-key/deadlock_key.cpp analysed without its peer file: some
# deadlocks are reported at other sites than there, with the same hashes.

TESTS_DIR = ../../..

ANALYZER = checkers
# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(ROOT_DIR) -isystem$(CLANG_INCLUDES)/c++/v1/ -c

INFER_OPTIONS = --starvation-only --no-deduplicate --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line_offset,bug_type,severity,hash,qualifier \
  --issues-tests

SOURCES = ../starvation-key/deadlock_key.cpp

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
