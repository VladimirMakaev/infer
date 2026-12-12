# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The target of each translation unit (translation_units[].target, section 5.1 of
# website/docs/summary-export.md): two units captured with different -D/-U sets record different
# command-line macros, next to the same triple and predefined target macros.

TESTS_DIR = ../../..

SOURCES = a.c b.c
CLANG_OPTIONS = -fsigned-char -c
INFER_OPTIONS = --no-default-checkers --pulse --bufferoverrun --debug-exceptions \
  --project-root $(TESTS_DIR) --jobs 1

# two captures into one results directory, each with its own macros (and the target probe:
# --summary-export-target), then the analysis
CAPTURE = $(INFER_BIN) capture --summary-export-target --results-dir $(INFER_OUT) \
    --project-root $(TESTS_DIR) -- \
    clang $(CLANG_OPTIONS) -DMODE_A -DLEVEL=1 a.c && \
  $(INFER_BIN) capture --continue --summary-export-target --results-dir $(INFER_OUT) \
    --project-root $(TESTS_DIR) -- \
    clang $(CLANG_OPTIONS) -DLEVEL=2 -U__STDC_HOSTED__ -DGONE -UGONE -UBACK -DBACK=3 b.c && \
  $(INFER_BIN) analyze --results-dir $(INFER_OUT) $(INFER_OPTIONS)

include $(TESTS_DIR)/summary-export.make
