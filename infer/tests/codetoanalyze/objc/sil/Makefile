# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR=../../..

SOURCES = $(sort $(wildcard *.m))

include $(TESTS_DIR)/base.make

.NOTPARALLEL:

default: test

# As in cpp/sil, each source file is copied to a temporary directory before
# capture, so that --dump-textual writes <name>.sil there and the dump names
# the file relative to that project root. The sources declare their own root
# classes and include no header, so no SDK is needed; -fobjc-weak gives
# __weak its meaning without ARC.
%.test.sil: %.m
	$(QUIET)$(call silent_on_success,Testing infer/clang textual in $(TEST_REL_DIR),\
	  tmpdir=$$(mktemp -d) && \
	  cp $< $$tmpdir/ && \
	  $(INFER_BIN) capture --dump-textual --project-root $$tmpdir -- \
	    clang -x objective-c -fblocks -fobjc-weak -fobjc-runtime=macosx-10.15 -c $$tmpdir/$< && \
	  cp $$tmpdir/$*.sil $*.test.sil && \
	  rm -rf $$tmpdir)

capture: $(SOURCES:.m=.test.sil)

# Verify that the dumped textual can be parsed back (dump-parse roundtrip): the
# re-capture must exit 0 and report no syntax error.
.PHONY: parse
parse: capture
	$(QUIET)error=0; for file in $(SOURCES) ; do \
	  base=$$(basename $$file .m) ; \
	  status=0 ; out=$$($(INFER_BIN) --capture-textual "$$base.test.sil" 2>&1) || status=$$? ; \
	  if [ $$status != 0 ] || grep -q "syntax error" <<< "$$out" ; then \
	    echo "PARSE ERROR in $$base.test.sil (exit status $$status):" ; \
	    echo "$$out" ; \
	    error=1 ; \
	  fi ; \
	done ; \
	if [ $$error = 1 ]; then exit 1; fi

.PHONY: test
test: capture parse
	$(QUIET)error=0; for file in $(SOURCES) ; do \
	  base=$$(basename $$file .m) ; \
	  diff -u "$$base.sil" "$$base.test.sil" || error=1 ; \
	done ; \
	if [ $$error = 1 ]; then exit 1; fi

.PHONY: replace
replace: capture
	$(QUIET)for file in $(SOURCES) ; do \
	  base=$$(basename $$file .m) ; \
	  mv "$$base.test.sil" "$$base.sil" ; \
	done

.PHONY: clean
clean:
	$(REMOVE_DIR) infer-out *.test.sil $(CLEAN_EXTRA)
