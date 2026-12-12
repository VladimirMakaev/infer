# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Makefiles that include this one must define TESTS_DIR and then include
# $(TESTS_DIR)/kotlinc.make.
#
# Makefiles that include this one must define the SOURCES variable, and may optionally define
# INFER_OPTIONS, INFERPRINT_OPTIONS, CLEAN_EXTRA.

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/java.make

CLEAN_EXTRA = *.class META-INF

# $(KOTLINC) can be a wrapper that gives kotlinc its Kotlin home itself, out of Infer's sight: name
# the configured home, if any, so that Infer adds the same kotlin-stdlib that kotlinc compiles with.
KOTLINC_FLAGS = -nowarn $${KOTLIN_HOME:+-kotlin-home "$$KOTLIN_HOME"}

infer-out$(TEST_SUFFIX)/report.json: $(SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(call silent_on_success,Testing infer/kotlin in $(TEST_REL_DIR),\
	  $(INFER_BIN) --kotlin-capture -o $(@D) $(INFER_OPTIONS) -- \
	  $(KOTLINC) $(KOTLINC_FLAGS) -cp "$(CLASSPATH)" $(SOURCES))
