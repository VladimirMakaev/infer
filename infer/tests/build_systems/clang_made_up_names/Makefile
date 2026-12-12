# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..
SRC_REL = ../codetoanalyze/made_up_names

# The clang plugin makes up a name for a declaration that has none -- an anonymous record or
# namespace, a lambda, a template argument that is one of those -- from the file it is in. The
# same sources are captured in several layouts and every layout of a group must give the same
# made-up names, issue qualifiers and bug hashes (the recipe fails otherwise):
# - root: from the project root with relative paths (rel), from outside two checkouts with
#   absolute paths (ckA, ckB), from a directory reached through a symlink with the default
#   project root (lnk), from a subdirectory (sub), and from the root's parent reached through a
#   symlink (above);
# - outside: the header in a directory beside the project root, reached by a relative path, in two
#   checkouts (outA, outB).
# The isolation-directory rule is tested in facebook-clang-plugins.
GROUPS = root outside
GROUP_root = rel ckA ckB lnk sub above
GROUP_outside = outA outB
LAYOUTS = $(foreach g,$(GROUPS),$(GROUP_$(g)))
INFER_OPTIONS = --pulse-only
INFERPRINT_OPTIONS = --issues-tests-fields procedure,line_offset,bug_type,qualifier --issues-tests
CLANG_OPTIONS = -x c++ -std=c++17 -c
CLEAN_EXTRA = layouts $(foreach l,$(LAYOUTS),infer-out-$(l) layout-$(l).txt)

include $(TESTS_DIR)/infer.make

L = $(CURDIR)/layouts
# project root option, working directory, include directory and main file of each layout
ROOT_rel = --project-root $(L)/ckA/proj
CWD_rel = $(L)/ckA/proj
INC_rel = inc
SRC_rel = main.cpp
ROOT_ckA = --project-root $(L)/ckA/proj
CWD_ckA = $(CURDIR)
INC_ckA = $(L)/ckA/proj/inc
SRC_ckA = $(L)/ckA/proj/main.cpp
ROOT_ckB = --project-root $(L)/ckB/deeper/proj
CWD_ckB = $(CURDIR)
INC_ckB = $(L)/ckB/deeper/proj/inc
SRC_ckB = $(L)/ckB/deeper/proj/main.cpp
# lnk -> ckA: the shell's PWD keeps the symlink, the default project root resolves it
ROOT_lnk =
CWD_lnk = $(L)/lnk/proj
INC_lnk = inc
SRC_lnk = main.cpp
ROOT_sub = --project-root $(L)/ckA/proj
CWD_sub = $(L)/ckA/proj/inc
INC_sub = .
SRC_sub = ../main.cpp
ROOT_above = --project-root $(L)/ckA/proj
CWD_above = $(L)/lnk
INC_above = proj/inc
SRC_above = proj/main.cpp
ROOT_outA = --project-root $(L)/outA/proj
CWD_outA = $(L)/outA/proj
INC_outA = ../shared
SRC_outA = main.cpp
ROOT_outB = --project-root $(L)/outB/x/proj
CWD_outB = $(L)/outB/x/proj
INC_outB = ../shared
SRC_outB = main.cpp

layouts/.stamp: $(SRC_REL)/anon.h $(SRC_REL)/main.cpp
	$(QUIET)$(REMOVE_DIR) layouts
	$(QUIET)for d in ckA/proj ckB/deeper/proj; do \
	  mkdir -p layouts/$$d/inc && cp $(SRC_REL)/main.cpp layouts/$$d/ \
	  && cp $(SRC_REL)/anon.h layouts/$$d/inc/; done
	$(QUIET)ln -s ckA layouts/lnk
	$(QUIET)for d in outA outB/x; do \
	  mkdir -p layouts/$$d/proj layouts/$$d/shared && cp $(SRC_REL)/main.cpp layouts/$$d/proj/ \
	  && cp $(SRC_REL)/anon.h layouts/$$d/shared/; done
	$(QUIET)touch $@

infer-out/report.json:
#	this test defines issues.exp.test directly from the runs below

define layout_rule
infer-out-$(1)/report.json: layouts/.stamp Makefile $$(CLANG_DEPS)
	$$(QUIET)$$(call silent_on_success,Made-up names in layout $(1),\
	  cd $$(CWD_$(1)) && $$(INFER_BIN) $$(INFER_OPTIONS) $$(ROOT_$(1)) \
	    -o $$(CURDIR)/infer-out-$(1) -- clang $$(CLANG_OPTIONS) -I$$(INC_$(1)) $$(SRC_$(1)))

layout-$(1).txt: infer-out-$(1)/report.json
	$$(QUIET)$$(INFER_BIN) debug --procedures --procedures-name --select all -o infer-out-$(1) \
	  | grep -v '^ ' | grep -E 'anonymous_|lambda_|<' | sort > $$@
	$$(QUIET)echo "--- issues" >> $$@
	$$(QUIET)$$(INFER_BIN) report -q $$(INFERPRINT_OPTIONS) /dev/stdout -o infer-out-$(1) \
	  | sort >> $$@
	$$(QUIET)echo "--- hashes" >> $$@
	$$(QUIET)python3 -c "import json,sys; \
	  print(*sorted(i['procedure'] + ' ' + i['hash'] for i in json.load(open(sys.argv[1]))), \
	  sep='\n')" infer-out-$(1)/report.json >> $$@
endef
$(foreach l,$(LAYOUTS),$(eval $(call layout_rule,$(l))))

first = $(firstword $(GROUP_$(1)))

issues.exp.test: $(foreach l,$(LAYOUTS),layout-$(l).txt)
	$(QUIET)$(REMOVE) $@
	$(QUIET)$(foreach g,$(GROUPS), \
	  echo "=== $(g): $(GROUP_$(g))" >> $@; \
	  cat layout-$(call first,$(g)).txt >> $@; \
	  $(foreach l,$(wordlist 2,99,$(GROUP_$(g))), \
	    if cmp -s layout-$(call first,$(g)).txt layout-$(l).txt; then \
	      echo "--- $(l): same as $(call first,$(g))" >> $@; \
	    else \
	      echo "--- $(l): DIFFERS from $(call first,$(g))" >> $@; \
	      diff layout-$(call first,$(g)).txt layout-$(l).txt >> $@ || true; \
	    fi; ))
	$(QUIET)if grep -q 'DIFFERS from' $@; then \
	  echo "made-up names differ between layouts, see $(CURDIR)/$@" >&2; exit 1; fi
