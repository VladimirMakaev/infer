# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The expected output is the summary export (infer/src/atd/jsonsummary.atd) of the sources as
# lines (one per procedure, disjunct and obligation), without the Infer version. The test also
# checks that the export does not depend on the order of Pulse's internal value ids. `char` is
# pinned signed so that the expected output is the same on every LP64 target.

TESTS_DIR = ../../..

SOURCES = $(sort $(wildcard *.c))
CLANG_OPTIONS = -fsigned-char -c
# --summary-export-target: the capture records each unit's target (translation_units[].target)
INFER_OPTIONS = --summary-export-target \
  --no-default-checkers --pulse --bufferoverrun --debug-exceptions \
  --project-root $(TESTS_DIR) --jobs 1

# the specification's examples come from these sources, and `make replace` rewrites them (this
# directory owns the specification); the test option is hidden from the help; the checks of
# summary_export_lines.py are themselves tested here
SPEC_EXAMPLES = write
HIDDEN_OPTION = summary-export-reverse-raw-order
LINES_SELFTEST = yes

include $(TESTS_DIR)/summary-export.make
