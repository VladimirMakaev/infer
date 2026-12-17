# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Infer passes its arguments to its subprocesses in a file it creates in TMPDIR. Run infer with
# TMPDIR set to an empty directory and list the files left there once infer has exited.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

TEST_TMPDIR = tmpdir
TEST_ERR = tmpdir.err

# do not leave a partial output.exp.test behind
.DELETE_ON_ERROR:

# start a recipe line with an empty TEST_TMPDIR, removed when the line's shell exits
define reset_tmpdir
  trap '$(REMOVE_DIR) $(TEST_TMPDIR) $(TEST_ERR)' EXIT && \
  $(REMOVE_DIR) $(TEST_TMPDIR) $(TEST_ERR) && mkdir $(TEST_TMPDIR)
endef

# append the files left in TEST_TMPDIR to $@
define list_tmpdir
  ls -A $(TEST_TMPDIR) | sed -e 's/\.tmp\.[0-9a-f]*$$/.tmp.XXXXXX/' >> $@
endef

# run infer with the arguments $(1), then append them and the files left in TEST_TMPDIR to $@
define run_infer_and_list_tmpdir
  $(reset_tmpdir) && echo '# infer $(1)' >> $@ && \
  TMPDIR=$(CURDIR)/$(TEST_TMPDIR) $(INFER_BIN) $(1) > /dev/null && \
  $(list_tmpdir)
endef

default: test

output.exp.test: $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(call run_infer_and_list_tmpdir,--version)
	$(QUIET)$(call run_infer_and_list_tmpdir,--help-format plain --help)
	$(QUIET)$(call run_infer_and_list_tmpdir,help --list-checkers)
#	no file may grow, so writing the arguments file fails: infer must report the error and still
#	delete the file; its stderr goes through a pipe, which the limit does not apply to
	$(QUIET)$(reset_tmpdir) && echo '# infer --version, failing to write the file' >> $@ && \
	( ulimit -f 0 && trap '' XFSZ && \
	  TMPDIR=$(CURDIR)/$(TEST_TMPDIR) $(INFER_BIN) --version > /dev/null ; \
	  echo "exit code $$?" >&2 ) 2>&1 | cat > $(TEST_ERR) && \
	{ grep -q 'File too large' $(TEST_ERR) && grep -q '^exit code [1-9]' $(TEST_ERR) || \
	  { cat $(TEST_ERR) >&2 ; false ; } ; } && \
	$(list_tmpdir)
#	--debug keeps the file on purpose: this shows that the test sees a file left behind
	$(QUIET)$(call run_infer_and_list_tmpdir,--debug --version)

.PHONY: print
print: output.exp.test

.PHONY: test
test: output.exp.test
	$(QUIET)cd $(TESTS_DIR) && \
	$(call check_no_diff,$(TEST_REL_DIR)/output.exp,$(TEST_REL_DIR)/output.exp.test)

.PHONY: replace
replace: output.exp.test
	cp $< output.exp

.PHONY: clean
clean:
	$(REMOVE_DIR) output.exp.test $(TEST_TMPDIR) $(TEST_ERR)
