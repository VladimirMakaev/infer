# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# --capture-textual next to the native capture of the same program (native.c, parity.sil): the
# same procedures are reported, and a procedure that cannot be captured with its body is a
# declaration with the same signature in both. The Textual errors are located and go to stderr.
# Exit status: the clang frontend captures a procedure without a body silently, while a Textual
# procedure with an error fails the capture unless --keep-going, as Hack's capture does.

TESTS_DIR = ../../..
CLEAN_EXTRA = infer-out-native infer-out-textual infer-out-exit* *.test *.o

include $(TESTS_DIR)/base.make

default: test

ANALYSIS = --pulse-only --pulse-report-issues-for-tests --no-progress-bar --project-root $(TESTS_DIR)

# reported procedures, then each procedure with whether it has a body, then the signature of the
# procedure without one
define summarize
	$(INFER_BIN) report -q -o $(1) --issues-tests-fields procedure,bug_type --issues-tests $(1)/r.txt && \
	{ cat $(1)/r.txt ; \
	  $(INFER_BIN) debug --procedures --procedures-definedness -o $(1) | grep -v -e source_file -e '^ *$$' ; \
	  $(INFER_BIN) debug --procedures --procedures-attributes -o $(1) \
	    | sed -n '/^not_defined_here/,/proc_id/p' | grep -E 'formals=|ret_type=' | sed -E 's/^ *; //' ; } > $(2)
endef

native.test: native.c $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-native && \
	$(INFER_BIN) $(ANALYSIS) -o infer-out-native -- clang -c native.c && \
	$(call summarize,infer-out-native,$@)

textual.test: parity.sil $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) infer-out-textual && \
	$(INFER_BIN) $(ANALYSIS) --keep-going -o infer-out-textual --capture-textual parity.sil \
	  > textual.stdout.test 2> textual.stderr.test && \
	$(call summarize,infer-out-textual,$@)

errors.test: textual.test
	$(QUIET){ echo "errors on stdout: $$(grep -c -E '^(SIL|Textual): ' textual.stdout.test || true)" ; \
	  grep -E '^(SIL|Textual): ' textual.stderr.test | sed -E 's| in [^ ]*/([^/ ]+\.sil)| in \1|' ; } > $@

exit-status.test: native.c parity.sil $(INFER_BIN)
	$(QUIET)for kg in '' --keep-going ; do \
	  st=0 ; $(INFER_BIN) capture --no-progress-bar $$kg -o infer-out-exit-native -- clang -c native.c \
	    > /dev/null 2>&1 || st=$$? ; echo "native $${kg:-without --keep-going}: exit $$st" ; \
	  st=0 ; $(INFER_BIN) capture --no-progress-bar $$kg -o infer-out-exit-textual \
	    --capture-textual parity.sil > /dev/null 2>&1 || st=$$? ; echo "textual $${kg:-without --keep-going}: exit $$st" ; \
	done > $@

.PHONY: test
test: native.test textual.test errors.test exit-status.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp,$(TEST_REL_DIR)/native.test) && \
	$(call check_no_diff,$(TEST_REL_DIR)/issues.exp,$(TEST_REL_DIR)/textual.test) && \
	$(call check_no_diff,$(TEST_REL_DIR)/errors.exp,$(TEST_REL_DIR)/errors.test) && \
	$(call check_no_diff,$(TEST_REL_DIR)/exit-status.exp,$(TEST_REL_DIR)/exit-status.test)

.PHONY: replace
replace: native.test errors.test exit-status.test
	cp native.test issues.exp
	cp errors.test errors.exp
	cp exit-status.test exit-status.exp

.PHONY: clean
clean:
	$(REMOVE_DIR) $(CLEAN_EXTRA)
