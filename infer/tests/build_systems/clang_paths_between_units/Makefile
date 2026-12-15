# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# One infer process translates the two units of one compiler command, and files change between
# them: a link is repointed, the preferred source of a header is removed. The second unit must see
# the files as they are when it is translated.

TESTS_DIR = ../..

INFERPRINT_OPTIONS = --issues-tests
CLEAN_EXTRA = repoint/alias.h repoint/barrier sibling/alias.c sibling/barrier

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

SOURCES = repoint/first.cpp repoint/second.cpp repoint/elsewhere.h \
  sibling/first.cpp sibling/alias.cpp sibling/alias.h

infer-out$(TEST_SUFFIX)/report.json: $(SOURCES) capture_two_units.sh $(CLANG_DEPS) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D)
	$(QUIET)ln -sf elsewhere.h repoint/alias.h
	$(QUIET)touch sibling/alias.c
	$(QUIET)$(call silent_on_success,Capturing two units around a repointed link,\
	  sh capture_two_units.sh $(INFER_BIN) $(CURDIR)/$(@D) $(CURDIR) repoint \
	    'ln -sf second.cpp alias.h' first.cpp second.cpp)
	$(QUIET)$(call silent_on_success,Capturing two units around a removed source,\
	  sh capture_two_units.sh $(INFER_BIN) $(CURDIR)/$(@D) $(CURDIR) sibling \
	    'rm alias.c' first.cpp alias.cpp)
	$(QUIET)$(call silent_on_success,Testing files that change between units,\
	  $(INFER_BIN) analyze --pulse-only --project-root $(CURDIR) -o $(@D))
