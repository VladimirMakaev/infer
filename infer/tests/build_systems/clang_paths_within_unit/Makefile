# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Files change while infer translates ONE unit; the declarations after the change must see the
# files as they are then. The preloaded change_at_marker.so makes the change at the first realpath
# of a path: MARKER, which a unit names in a #line between two declarations, or the unit's alias.
# - repoint: a link is repointed to the unit;
# - sibling: the preferred source of a header is removed;
# - hard_link: a link is repointed from a hard link of the unit to the unit, the same file;
# - restored: a link to the unit names another file during the first realpath of the link only.
# Files under */outside/ are skipped like files outside the project. Linux only (LD_PRELOAD).

TESTS_DIR = ../..

INFERPRINT_OPTIONS = --issues-tests
LINKS = repoint/alias.h repoint/alias_next hard_link/alias.h hard_link/alias_next hard_link/outside \
  restored/alias.h restored/alias_away restored/alias_back
CLEAN_EXTRA = change_at_marker.so $(LINKS) sibling/alias.c */fired */*.o

include $(TESTS_DIR)/infer.make
include $(TESTS_DIR)/clang-base.make

SOURCES = repoint/main.cpp repoint/elsewhere.h sibling/alias.cpp sibling/alias.h \
  hard_link/main.cpp restored/main.cpp restored/outside/elsewhere.h
MARKER = $(CURDIR)/change_at_marker.c
RESTORED_ALIAS = $(CURDIR)/restored/alias.h

change_at_marker.so: change_at_marker.c
	$(QUIET)$(CC) -shared -fPIC -o $@ $< -ldl

# capture DIR UNIT TRIGGER CHANGE [REPLACEMENT] [RESTORE]: capture DIR/UNIT; at the first realpath
# of TRIGGER, rename DIR/REPLACEMENT over DIR/CHANGE (or remove it), then DIR/RESTORE over it
capture_changing = cd $(1) && $(REMOVE) fired && \
  LD_PRELOAD=$(CURDIR)/change_at_marker.so INFER_TEST_TRIGGER=$(3) \
  INFER_TEST_CHANGE=$(CURDIR)/$(1)/$(4) INFER_TEST_REPLACEMENT=$(if $(5),$(CURDIR)/$(1)/$(5)) \
  INFER_TEST_RESTORE=$(if $(6),$(CURDIR)/$(1)/$(6)) INFER_TEST_FIRED=$(CURDIR)/$(1)/fired \
  $(INFER_BIN) capture --continue --jobs 1 --project-root $(CURDIR) \
    --skip-translation-headers $(1)/outside/ -o $(CURDIR)/$(@D) -- \
    clang -x c++ -c $(2) -DALIAS='"$(CURDIR)/$(1)/alias.h"' -DMARKER='"$(MARKER)"' \
    -DUNIT='"$(CURDIR)/$(1)/$(2)"' && \
  { test -f fired || { echo 'change_at_marker.so made no change'; exit 1; }; }

infer-out$(TEST_SUFFIX)/report.json: $(SOURCES) change_at_marker.so $(CLANG_DEPS) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(@D)
	$(QUIET)ln -sf elsewhere.h repoint/alias.h
	$(QUIET)ln -sf main.cpp repoint/alias_next
	$(QUIET)touch sibling/alias.c
	$(QUIET)mkdir -p hard_link/outside
	$(QUIET)ln -f hard_link/main.cpp hard_link/outside/main.cpp
	$(QUIET)ln -sf outside/main.cpp hard_link/alias.h
	$(QUIET)ln -sf main.cpp hard_link/alias_next
	$(QUIET)ln -sf main.cpp restored/alias.h
	$(QUIET)ln -sf outside/elsewhere.h restored/alias_away
	$(QUIET)ln -sf main.cpp restored/alias_back
	$(QUIET)$(call silent_on_success,Capturing a unit while a link is repointed,\
	  $(call capture_changing,repoint,main.cpp,$(MARKER),alias.h,alias_next))
	$(QUIET)$(call silent_on_success,Capturing a unit while a source is removed,\
	  $(call capture_changing,sibling,alias.cpp,$(MARKER),alias.c))
	$(QUIET)$(call silent_on_success,Capturing a unit while a link moves to the same file,\
	  $(call capture_changing,hard_link,main.cpp,$(MARKER),alias.h,alias_next))
	$(QUIET)$(call silent_on_success,Capturing a unit while a link changes and changes back,\
	  $(call capture_changing,restored,main.cpp,$(RESTORED_ALIAS),alias.h,alias_away,alias_back))
	$(QUIET)$(call silent_on_success,Testing files that change within a unit,\
	  $(INFER_BIN) analyze --pulse-only --project-root $(CURDIR) -o $(@D))
