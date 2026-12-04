# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# An internal error on one Textual file rejects that file only: the other files are still
# captured and analysed, and each rejection is reported.

TESTS_DIR = ../../..
INFER_OUT ?= infer-out$(TEST_SUFFIX)
INFERPRINT_OPTIONS = --issues-tests
CLEAN_EXTRA = capture.log errors.exp.test exit-status.test infer-out-exit*

include $(TESTS_DIR)/infer.make

SOURCES = $(sort $(wildcard *.sil))
CAPTURE_CMD = $(patsubst %.sil, --capture-textual %.sil,$(SOURCES))

default: test

$(INFER_OUT)/report.json: $(SOURCES) $(INFER_BIN)
	$(QUIET)$(INFER_BIN) --no-progress-bar --pulse-only --debug-exceptions --keep-going \
	  -o $(INFER_OUT) $(CAPTURE_CMD) > capture.log 2>&1 || { cat capture.log; exit 1; }

# the rejection messages, file names only
errors.exp.test: $(INFER_OUT)/report.json
	$(QUIET)grep -oE '(Textual: [A-Za-z ]*Error|SIL: Consistency Error): .*' capture.log \
	  | sed -E 's| in [^ ]*/([^/ ]+\.sil)| in \1|' | LC_ALL=C sort > $@

.PHONY: check_errors
check_errors: errors.exp.test
	$(QUIET)diff -u errors.exp errors.exp.test

# the exit status, as for the other frontends: 3 when a file is rejected, unless --keep-going
exit-status.test: $(SOURCES) $(INFER_BIN)
	$(QUIET)st=0 ; $(INFER_BIN) capture --no-progress-bar -o infer-out-exit $(CAPTURE_CMD) \
	  > /dev/null 2>&1 || st=$$? ; echo "files rejected: exit $$st" > $@
	$(QUIET)st=0 ; $(INFER_BIN) capture --no-progress-bar --keep-going -o infer-out-exit-kg \
	  $(CAPTURE_CMD) > /dev/null 2>&1 || st=$$? ; echo "files rejected, --keep-going: exit $$st" >> $@
	$(QUIET)st=0 ; $(INFER_BIN) capture --no-progress-bar -o infer-out-exit-ok \
	  --capture-textual good_null_deref.sil > /dev/null 2>&1 || st=$$? ; \
	  echo "no file rejected: exit $$st" >> $@

.PHONY: check_exit_status
check_exit_status: exit-status.test
	$(QUIET)diff -u exit-status.exp exit-status.test

test: check_errors check_exit_status
