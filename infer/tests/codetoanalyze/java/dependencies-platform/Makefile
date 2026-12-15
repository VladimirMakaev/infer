# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# javac runs first, outside infer, and infer captures what it produced with --dependencies, given
# the class path a build system passes: a boot class path entry, a library next to a jar named
# rt.jar that is not a Java runtime, and a multi-release jar.

TESTS_DIR = ../../..

INFER_OPTIONS = --dependencies --pulse-only --debug-exceptions
INFERPRINT_OPTIONS = --issues-tests
SOURCES = Caller.java
BUILD = $(CURDIR)/build
PLATFORM = $(BUILD)/platform
SIBLING = $(BUILD)/sibling
VERSIONED = $(BUILD)/versioned
LIBRARY = $(BUILD)/library
CLASSPATH_GIVEN = $(LIBRARY):$(SIBLING)/rt.jar:$(SIBLING)/helper:$(VERSIONED).jar
CLEAN_EXTRA = $(BUILD)

include $(TESTS_DIR)/infer.make

infer-out$(TEST_SUFFIX)/report.json: $(JAVA_DEPS) $(MAKEFILE_LIST) $(wildcard *.java)
	$(QUIET)$(REMOVE_DIR) $(BUILD)
	$(QUIET)$(MKDIR_P) $(SIBLING) $(VERSIONED)/META-INF/versions/11
	$(QUIET)$(JAVAC) -g --release 21 -d $(PLATFORM) PlatformSupport.java
	$(QUIET)$(JAVAC) -g --release 21 -d $(SIBLING)/helper Shapes.java
	$(QUIET)jar cf $(SIBLING)/rt.jar -C $(PLATFORM) .
	$(QUIET)$(JAVAC) -g --release 21 -d $(VERSIONED) VersionedSupport.java BaseOnly.java
	$(QUIET)$(JAVAC) -g --release 11 -d $(VERSIONED)/META-INF/versions/11 VersionedSupport11.java
	$(QUIET)printf 'Multi-Release: true\n' > $(BUILD)/manifest.txt
	$(QUIET)jar cfm $(VERSIONED).jar $(BUILD)/manifest.txt -C $(VERSIONED) .
	$(QUIET)$(JAVAC) -g --release 21 -d $(LIBRARY) -cp $(PLATFORM):$(SIBLING)/helper:$(VERSIONED).jar \
	  EntryBoot.java EntrySibling.java EntryVersioned.java
	$(QUIET)$(JAVAC) -g --release 21 -d $(BUILD)/caller -cp $(LIBRARY) $(SOURCES)
	$(QUIET)$(call silent_on_success,Testing dependencies on platform and versioned classes in $(TEST_REL_DIR),\
	  $(INFER_BIN) capture --results-dir $(@D) $(INFER_OPTIONS) \
	    --generated-classes $(BUILD)/caller --bootclasspath $(PLATFORM) \
	    --classpath $(CLASSPATH_GIVEN) --sources $(SOURCES) && \
	  $(INFER_BIN) analyze --results-dir $(@D) $(INFER_OPTIONS))
