# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

ROOT_DIR = ../../../../..
include $(ROOT_DIR)/Makefile.config



default: compile

.PHONY: print replace test clean textual_roundtrip_test textual_roundtrip_suites
print replace test clean textual_roundtrip_test textual_roundtrip_suites:
	$(QUIET)INFER_ARGS=--Xclang^-std=c++11 $(MAKE) -C ../pulse TEST_SUFFIX=-11 TEST_RESULT_SUFFIX=-11 ROOT_REL_SUFFIX=-11  $@
