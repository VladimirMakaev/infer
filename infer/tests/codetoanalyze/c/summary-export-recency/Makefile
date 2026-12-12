# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The summary export when Pulse forgets a field binding: with --pulse-recency-limit 2 the post of f3
# no longer binds s->a, which the pre reads; the export lists it in post_unknown (section 6.2 of
# website/docs/summary-export.md).

TESTS_DIR = ../../..

SOURCES = $(sort $(wildcard *.c))
CLANG_OPTIONS = -fsigned-char -c
# --summary-export-target: the capture records each unit's target (translation_units[].target)
INFER_OPTIONS = --summary-export-target \
  --no-default-checkers --pulse --bufferoverrun --debug-exceptions \
  --pulse-recency-limit 2 \
  --project-root $(TESTS_DIR) --jobs 1

# the specification quotes a harness of f3: checked here, never rewritten (c/summary-export owns
# the specification)
SPEC_EXAMPLES = check

include $(TESTS_DIR)/summary-export.make
