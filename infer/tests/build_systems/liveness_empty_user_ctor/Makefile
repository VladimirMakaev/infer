# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Liveness reports an unused local built by a default constructor that only builds a value. An
# incremental analysis after an edit of the constructor, of its class or of a header must report
# what an analysis from scratch reports, and captures in any order must agree. The residual
# scenarios pin the documented limitation of a changed files index that lists only a header. See
# run.py.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

INCREMENTAL = body flag_forward flag_reverse owner_forward owner_reverse owner_analyzed \
  owner_split header_forward header_reverse inline_forward inline_reverse split_forward \
  split_reverse compdb_forward compdb_reverse extensionless_forward extensionless_reverse \
  macro_procedure wrapped_forward wrapped_reverse wrapped_analyzed wrapped_analyzed_reverse \
  wrapped_split wrapped_split_reverse
RESIDUAL = residual_forward residual_reverse

default: test

.PHONY: print
print: $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing liveness constructor facts in $(TEST_REL_DIR),\
	  INFER_BIN=$(INFER_BIN) ./run.py)

.PHONY: test
test: print
	$(QUIET)$(call check_no_diff,body.exp,body.incremental.exp.test)
	$(QUIET)$(call check_no_diff,body.exp,body.clean.exp.test)
	$(QUIET)$(call check_no_diff,flag_forward.exp,flag_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,flag_forward.exp,flag_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,flag_reverse.exp,flag_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,flag_reverse.exp,flag_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,owner_forward.exp,owner_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,owner_forward.exp,owner_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,owner_reverse.exp,owner_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,owner_reverse.exp,owner_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,owner_analyzed.exp,owner_analyzed.incremental.exp.test)
	$(QUIET)$(call check_no_diff,owner_analyzed.exp,owner_analyzed.clean.exp.test)
	$(QUIET)$(call check_no_diff,owner_split.exp,owner_split.incremental.exp.test)
	$(QUIET)$(call check_no_diff,owner_split.exp,owner_split.clean.exp.test)
	$(QUIET)$(call check_no_diff,header_forward.exp,header_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,header_forward.exp,header_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,header_reverse.exp,header_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,header_reverse.exp,header_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,inline_forward.exp,inline_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,inline_forward.exp,inline_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,inline_reverse.exp,inline_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,inline_reverse.exp,inline_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,split_forward.exp,split_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,split_forward.exp,split_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,split_reverse.exp,split_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,split_reverse.exp,split_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,compdb_forward.exp,compdb_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,compdb_forward.exp,compdb_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,compdb_reverse.exp,compdb_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,compdb_reverse.exp,compdb_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,extensionless_forward.exp,extensionless_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,extensionless_forward.exp,extensionless_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,extensionless_reverse.exp,extensionless_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,extensionless_reverse.exp,extensionless_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,macro_procedure.exp,macro_procedure.incremental.exp.test)
	$(QUIET)$(call check_no_diff,macro_procedure.exp,macro_procedure.clean.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_forward.exp,wrapped_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_forward.exp,wrapped_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_reverse.exp,wrapped_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_reverse.exp,wrapped_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_analyzed.exp,wrapped_analyzed.incremental.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_analyzed.exp,wrapped_analyzed.clean.exp.test)
	$(QUIET)$(call check_no_diff,\
	  wrapped_analyzed_reverse.exp,\
	  wrapped_analyzed_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_analyzed_reverse.exp,wrapped_analyzed_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_split.exp,wrapped_split.incremental.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_split.exp,wrapped_split.clean.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_split_reverse.exp,wrapped_split_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,wrapped_split_reverse.exp,wrapped_split_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,\
	  residual_forward.incremental.exp,\
	  residual_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,residual_forward.exp,residual_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,\
	  residual_reverse.incremental.exp,\
	  residual_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,residual_reverse.exp,residual_reverse.clean.exp.test)
	$(QUIET)$(call check_no_diff,order.exp,order_off_on.exp.test)
	$(QUIET)$(call check_no_diff,order.exp,order_on_off.exp.test)

.PHONY: replace
replace: print
	$(QUIET)$(foreach s,$(INCREMENTAL) $(RESIDUAL),$(COPY) $(s).clean.exp.test $(s).exp;)
	$(QUIET)$(foreach s,$(RESIDUAL),$(COPY) $(s).incremental.exp.test $(s).incremental.exp;)
	$(QUIET)$(COPY) order_off_on.exp.test order.exp

.PHONY: clean
clean:
	$(REMOVE_DIR) src infer-out-* *.test
