# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# the source is shared with ../bufferoverrun, analysed there at the default timeout
CLANG_OPTIONS = -c
INFER_OPTIONS = --project-root $(TESTS_DIR) --bufferoverrun-only --debug-exceptions \
                --bo-field-depth-limit 6 --timeout 0.1
INFERPRINT_OPTIONS = --issues-tests

SOURCES = ../bufferoverrun/budget.c

include $(TESTS_DIR)/clang.make
