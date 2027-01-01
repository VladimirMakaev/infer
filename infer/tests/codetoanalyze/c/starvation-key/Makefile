# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Hashes of deadlock reports: lock names tell them apart; see
# ../starvation-key-same-name for two files with one base name.

TESTS_DIR = ../../..

ANALYZER = checkers
CLANG_OPTIONS = -c

INFER_OPTIONS = --starvation-only --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line_offset,bug_type,severity,hash,qualifier \
  --issues-tests

SOURCES = names.c worker.c

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
