# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# A target whose record layout is not natural alignment: a write of the first bytes counts as a
# write of the whole object. Syntax only, as the clang of the plugin may not generate code for it.

CLANG_OPTIONS = -target s390x-linux-gnu -fsyntax-only
INFER_OPTIONS = --pulse-only --debug-exceptions --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.c)

include $(TESTS_DIR)/clang.make
