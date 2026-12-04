# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Liveness reads a constructor defined in another file, its body and the empty user-provided
# constructor flag, to decide whether an unused object is a dead store. When either changes, an
# incremental analysis must report what an analysis from scratch of the same sources reports. See
# run.py for the scenarios.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

SCENARIOS = body flag_forward flag_reverse

default: test

.PHONY: print
print: $(INFER_BIN) $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing incremental liveness in $(TEST_REL_DIR),\
	  INFER_BIN=$(INFER_BIN) ./run.py)

.PHONY: test
test: print
	$(QUIET)$(call check_no_diff,body.exp,body.incremental.exp.test)
	$(QUIET)$(call check_no_diff,body.exp,body.clean.exp.test)
	$(QUIET)$(call check_no_diff,flag_forward.exp,flag_forward.incremental.exp.test)
	$(QUIET)$(call check_no_diff,flag_forward.exp,flag_forward.clean.exp.test)
	$(QUIET)$(call check_no_diff,flag_reverse.exp,flag_reverse.incremental.exp.test)
	$(QUIET)$(call check_no_diff,flag_reverse.exp,flag_reverse.clean.exp.test)

.PHONY: replace
replace: print
	$(QUIET)$(foreach s,$(SCENARIOS),$(COPY) $(s).clean.exp.test $(s).exp;)

.PHONY: clean
clean:
	$(REMOVE_DIR) src infer-out-* *.exp.test
