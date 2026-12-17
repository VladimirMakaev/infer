# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Same options as ../bufferoverrun. A separate directory, because a C library
# definition of strcmp in the capture would change every strcmp call of the
# shared bufferoverrun tests.

TESTS_DIR = ../../..

CLANG_OPTIONS = -c
INFER_OPTIONS = --project-root $(TESTS_DIR) --bufferoverrun-only --debug-exceptions \
                --bo-field-depth-limit 6
INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.c)

include $(TESTS_DIR)/clang.make
