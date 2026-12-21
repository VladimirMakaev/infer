# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

# two of the four files do not compile on purpose: the test checks that infer reports them
INFER_OPTIONS = --keep-going --jobs 4 --no-default-checkers --pulse --project-root $(TESTS_DIR)
# The capture of deep_nesting.c also runs with a 32 KB OCaml stack from the environment, which
# the frontend raises: the test checks that the nested expression is still captured and analyzed.
SMALL_STACK = OCAMLRUNPARAM=l=4k
DEEP_NESTING = ../codetoanalyze/clang_compilation_db_failures/deep_nesting.c
SOURCES = $(wildcard ../codetoanalyze/clang_compilation_db_failures/*.c)
CLEAN_EXTRA = compile_commands.json console*.log issues*.test.txt infer-out-small-stack

default: test

compile_commands.json: compile_commands.json.in
	$(QUIET)sed -e 's#%pwd%#$(CURDIR)#g' $< > $@ || $(REMOVE) $@

issues.exp.test: compile_commands.json $(SOURCES) $(MAKEFILE_LIST) $(CLANG_DEPS)
	$(QUIET)$(REMOVE_DIR) infer-out-small-stack
	$(QUIET)$(call silent_on_success,Clang compilation database with failing commands,\
	  $(INFER_BIN) $(INFER_OPTIONS) --compilation-database $< > console.log 2>&1 && \
	  $(INFER_BIN) report -q --issues-tests issues.test.txt)
	$(QUIET)$(call silent_on_success,Capture with a small OCaml stack,\
	  $(SMALL_STACK) $(INFER_BIN) capture --keep-going --project-root $(TESTS_DIR) \
	    -o infer-out-small-stack -- clang -c $(DEEP_NESTING) -o /dev/null \
	    > console-small-stack.log 2>&1 && \
	  $(INFER_BIN) analyze $(INFER_OPTIONS) -o infer-out-small-stack \
	    >> console-small-stack.log 2>&1 && \
	  $(INFER_BIN) report -q -o infer-out-small-stack --issues-tests issues-small-stack.test.txt)
	$(QUIET){ grep "compilation commands failed" console.log || true; cat issues.test.txt; \
	  echo "with a 32 KB OCaml stack:"; cat issues-small-stack.test.txt; \
	  echo "stack overflows: $$(grep -c "Stack overflow" console-small-stack.log)"; } > $@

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
	$(REMOVE_DIR) infer-out issues.exp.test $(CLEAN_EXTRA)
