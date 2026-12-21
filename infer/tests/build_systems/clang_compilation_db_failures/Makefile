# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

# two of the four commands do not compile on purpose: the test checks that infer reports them
INFER_OPTIONS = --keep-going --jobs 4 --no-default-checkers --pulse --project-root $(TESTS_DIR)
# The other captures run with a 32 KB OCaml stack, which the frontend overflows on the nested
# expression of deep_nesting.c: the test checks that infer reports that file, once also when a
# cached capture compiles it twice and is merged into another one, that a continued capture
# does not report it again, that copies of it in two project roots are two files, and that
# records which cannot be read or removed hide neither the other files nor a later finding.
SMALL_STACK = OCAMLRUNPARAM=l=4k
CAPTURE_OPTIONS = --keep-going --jobs 4 --project-root $(TESTS_DIR)
ROOTS_OPTIONS = --keep-going --jobs 4 --workspace $(CURDIR)
DEEP_NESTING = ../codetoanalyze/clang_compilation_db_failures/deep_nesting.c
COMPILES = ../codetoanalyze/clang_compilation_db_failures/compiles.c
SOURCES = $(wildcard ../codetoanalyze/clang_compilation_db_failures/*.c)
OUTS = infer-out-small-stack infer-out-cached-target infer-out-merged infer-out-left \
  infer-out-right infer-out-roots
CLEAN_EXTRA = compile_commands.json issues*.test.txt *.log $(OUTS) roots

# the source file of each record of a results directory
define records
  { head -q -n 1 $(1)/capture_errors/* 2> /dev/null || true; } | sort
endef

# the capture_errors events of a results directory, with their values
define events
  { cat $(1)/stats/*.jsonl 2> /dev/null || true; } | \
    sed -n -e 's/.*"value":\([0-9]*\).*"event":"\(count\.capture_errors[^"]*\)".*/\2 \1/p'
endef

default: test

compile_commands.json: compile_commands.json.in
	$(QUIET)sed -e 's#%pwd%#$(CURDIR)#g' $< > $@ || $(REMOVE) $@

issues.exp.test: compile_commands.json $(SOURCES) $(MAKEFILE_LIST) $(CLANG_DEPS)
	$(QUIET)chmod -f u+w infer-out-roots/capture_errors || true
	$(QUIET)$(REMOVE_DIR) $(OUTS)
	$(QUIET)$(call silent_on_success,Clang compilation database with failing commands,\
	  $(INFER_BIN) $(INFER_OPTIONS) --compilation-database $< > console.log 2>&1 && \
	  $(INFER_BIN) report -q --issues-tests issues.test.txt)
	$(QUIET)$(call silent_on_success,Capture that raises with a small stack,\
	  $(SMALL_STACK) $(INFER_BIN) capture $(CAPTURE_OPTIONS) -o infer-out-small-stack \
	    --compilation-database $< > console-small-stack.log 2>&1)
	$(QUIET)$(call silent_on_success,Cached capture that raises,\
	  $(SMALL_STACK) $(INFER_BIN) capture --buck $(CAPTURE_OPTIONS) -o infer-out-cached-target \
	    -- clang -fsyntax-only $(DEEP_NESTING) $(DEEP_NESTING) > console-cached-target.log 2>&1)
	$(QUIET)$(call silent_on_success,Merging the cached capture,\
	  $(INFER_BIN) capture --project-root $(TESTS_DIR) -o infer-out-merged \
	    --merge-capture $$(realpath infer-out-cached-target) > console-merged.log 2>&1)
	$(QUIET){ grep "compilation commands failed" console.log || true; cat issues.test.txt; \
	  grep "capture raised an exception" console.log console-small-stack.log \
	    console-cached-target.log console-merged.log || true; \
	  echo "raises in the cached capture: $$(grep -c 'ERROR RUNNING CAPTURE' console-cached-target.log)"; \
	  echo "records of the small-stack capture:"; $(call records,infer-out-small-stack); \
	  echo "records of the merged capture:"; $(call records,infer-out-merged); } > $@
#	a stale non-directory in the way of the records neither stops a continued capture nor passes
#	for its failures
	$(QUIET)$(REMOVE_DIR) infer-out-small-stack/capture_errors
	$(QUIET)echo stale > infer-out-small-stack/capture_errors
	$(QUIET)$(call silent_on_success,Continued capture,\
	  $(INFER_BIN) capture $(CAPTURE_OPTIONS) -o infer-out-small-stack --continue \
	    -- clang -c $(COMPILES) -o /dev/null > console-continued.log 2>&1)
	$(QUIET){ grep "capture raised an exception" console-continued.log || true; \
	  echo "records of the continued capture:"; $(call records,infer-out-small-stack); } >> $@
#	the same file in two project roots of a workspace is two files, and an incomplete record
#	makes the list incomplete without hiding them
	$(QUIET)$(REMOVE_DIR) roots
	$(QUIET)mkdir -p roots/left roots/right
	$(QUIET)cp $(DEEP_NESTING) roots/left/ && cp $(DEEP_NESTING) roots/right/
	$(QUIET)$(call silent_on_success,Captures that raise in two project roots,\
	  for root in left right; do \
	    $(SMALL_STACK) $(INFER_BIN) capture $(ROOTS_OPTIONS) --project-root $(CURDIR)/roots/$$root \
	      -o infer-out-$$root -- clang -fsyntax-only roots/$$root/deep_nesting.c \
	      > console-$$root.log 2>&1 || exit 1; \
	  done)
	$(QUIET)touch infer-out-left/capture_errors/00000000000000000000000000000000
	$(QUIET)$(call silent_on_success,Merging the captures of two project roots,\
	  $(INFER_BIN) capture $(ROOTS_OPTIONS) --project-root $(CURDIR)/roots -o infer-out-roots \
	    --merge-capture $(CURDIR)/infer-out-left --merge-capture $(CURDIR)/infer-out-right \
	    > console-roots.log 2>&1)
	$(QUIET){ { grep "capture raised an exception" console-roots.log || true; } \
	    | sed -e 's# [^ ]*/infer-out-left/# infer-out-left/#'; \
	  echo "events of the merged roots:"; $(call events,infer-out-roots); \
	  echo "records of the merged roots:"; $(call records,infer-out-roots); } >> $@
#	records that cannot be removed stop neither a new capture nor its analysis, and do not pass
#	for its failures: run by a user other than root, the capture warns that it cannot list them
	$(QUIET)chmod a-w infer-out-roots/capture_errors
	$(QUIET){ rc=0; \
	  $(INFER_BIN) $(INFER_OPTIONS) -o infer-out-roots -- clang -fsyntax-only $(COMPILES) \
	    > console-locked.log 2>&1 || rc=$$?; \
	  chmod u+w infer-out-roots/capture_errors 2> /dev/null || true; \
	  echo "rc of the capture and analysis over locked records: $$rc"; \
	  if grep -q "cannot be listed" console-locked.log || \
	    ! ls infer-out-roots/capture_errors/* > /dev/null 2>&1; then \
	    echo "earlier records removed or not listed: yes"; \
	  else echo "earlier records removed or not listed: no"; fi; \
	  grep "capture raised an exception on" console-locked.log || true; \
	  $(INFER_BIN) report -q -o infer-out-roots --issues-tests issues-locked.test.txt && \
	    cat issues-locked.test.txt; } >> $@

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
