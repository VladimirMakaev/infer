# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# Records packed by a compilation flag rather than by an attribute: their layout cannot be computed
# from the field types, so a write of the first bytes counts as a write of the whole object.

CLANG_OPTIONS = -c -fpack-struct=1
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.c)

include $(TESTS_DIR)/clang.make
