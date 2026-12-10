# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# javac runs first, outside infer, and infer captures what it produced from a classpath with no
# platform classes. --no-read-java-modules keeps infer from finding a JDK of its own, so every JDK
# type stays a placeholder without supertypes, whatever JDK the machine has. The dependency is
# compiled onto the classpath and never captured, like a library jar.

TESTS_DIR = ../..

INFER_OPTIONS = --racerd-only --debug-exceptions --no-read-java-modules
INFERPRINT_OPTIONS = --issues-tests
SOURCES = Containers.java
DEPENDENCY_SOURCES = dependency/ExternalFactory.java dependency/LibrarySets.java
CLASSES_DIR = classes
DEPENDENCY_DIR = dependency-classes
CLEAN_EXTRA = $(CLASSES_DIR) $(DEPENDENCY_DIR) *.class

include $(TESTS_DIR)/java.make
include $(TESTS_DIR)/infer.make

$(INFER_OUT)/report.json: $(JAVA_DEPS) $(SOURCES) $(DEPENDENCY_SOURCES) $(MAKEFILE_LIST)
	$(QUIET)$(REMOVE_DIR) $(CLASSES_DIR) $(DEPENDENCY_DIR)
	$(QUIET)$(MKDIR_P) $(CLASSES_DIR) $(DEPENDENCY_DIR)
	$(QUIET)$(JAVAC) -g -d $(DEPENDENCY_DIR) $(DEPENDENCY_SOURCES)
	$(QUIET)$(JAVAC) -g -cp "$(CLASSPATH):$(DEPENDENCY_DIR)" -d $(CLASSES_DIR) $(SOURCES)
	$(QUIET)$(call silent_on_success,Testing RacerD on a classpath without platform classes in $(TEST_REL_DIR),\
	  $(INFER_BIN) capture --project-root $(TESTS_DIR) -o $(@D) $(INFER_OPTIONS) \
	    --generated-classes $(CLASSES_DIR) \
	    --classpath "$(INFER_ANNOTATIONS_JAR):$(DEPENDENCY_DIR)" --sources $(SOURCES) && \
	  $(INFER_BIN) analyze --project-root $(TESTS_DIR) -o $(@D) $(INFER_OPTIONS))
