# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Deadlock reports and their hashes with the peer file in the analysis; see
# ../starvation-key-without-peer for the same file analysed alone. Both sides
# of an inversion report with --no-deduplicate, so the site of an inversion
# can move too.

TESTS_DIR = ../../..

ANALYZER = checkers
# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(ROOT_DIR) -isystem$(CLANG_INCLUDES)/c++/v1/ -c

INFER_OPTIONS = --starvation-only --no-deduplicate --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line_offset,bug_type,severity,hash,qualifier \
  --issues-tests

SOURCES = deadlock_key.cpp deadlock_key_peer.cpp temporaries.cpp

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
