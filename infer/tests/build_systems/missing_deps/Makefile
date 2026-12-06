# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..
INFERPRINT_OPTIONS= --issues-tests
CLEAN_EXTRA = *.o *-out *.index

include $(TESTS_DIR)/infer.make

export INFER_BIN

infer-out$(TEST_SUFFIX)/report.json: $(SOURCES) $(MAKEFILE_LIST) refuse_other_version.py
	$(MAKE) clean
	$(QUIET)$(call silent_on_success,Refusing data of another version in $(TEST_REL_DIR),\
	  ./refuse_other_version.py)
	$(QUIET)$(call silent_on_success,Testing distributed analysis in $(TEST_REL_DIR), ./dist.py)
