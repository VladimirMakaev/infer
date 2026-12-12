# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The expected output is the summary export (infer/src/atd/jsonsummary.atd) of the sources as
# lines (one per procedure, disjunct and obligation), without the Infer version. The test also
# checks that the export does not depend on the order of Pulse's internal value ids. `char` is
# pinned signed and the C++ library is the bundled libc++, so that the expected output is the same
# on every LP64 target.

TESTS_DIR = ../../..

SOURCES = $(sort $(wildcard *.cpp))
HEADERS = $(wildcard *.h)
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -fsigned-char -c
# --summary-export-target: the capture records each unit's target (translation_units[].target)
INFER_OPTIONS = --summary-export-target \
  --no-default-checkers --pulse --bufferoverrun --debug-exceptions \
  --project-root $(TESTS_DIR) --jobs 1

include $(TESTS_DIR)/summary-export.make
