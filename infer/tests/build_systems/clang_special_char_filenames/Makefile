# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

INFERPRINT_OPTIONS = --issues-tests
CLEAN_EXTRA = apostrophe argfile bom cdb driver emptyvalue flagvalue linkerbom nested nestedbom \
  xclang compile_commands.json

include $(TESTS_DIR)/infer.make

# the file names are made and quoted by capture.sh: make has its own rules for both
infer-out/report.json: capture.sh compile_commands.json.in Makefile $(CLANG_DEPS)
	$(QUIET)$(call silent_on_success,Capture of file names with quotes and backslashes,\
	  bash capture.sh $(INFER_BIN) $(CURDIR)/$(@D))
