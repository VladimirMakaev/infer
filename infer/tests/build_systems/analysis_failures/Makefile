# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

SOURCES = ../codetoanalyze/hello.c

default: test

issues.exp.test: $(CLANG_DEPS) $(SOURCES) $(MAKEFILE_LIST) run.sh
	$(QUIET)$(call silent_on_success,Testing the analysis failures file,\
	  ./run.sh $(INFER_BIN) $(SOURCES) $@)

.PHONY: print
print: issues.exp.test

.PHONY: test
test: issues.exp.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp,$(TEST_REL_DIR)/issues.exp.test)

.PHONY: replace
replace: issues.exp.test
	cp $< issues.exp

.PHONY: clean
clean:
	rm -rf issues.exp.test infer-out
