# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../..

include $(TESTS_DIR)/base.make

# NativeMethods.java and NativeCaller.java as two targets: the second one has the first one, and
# ClasspathDeclarations, only on its classpath. Their captures are merged in both orders, or made
# into one results directory in both orders.
CAPTURE = $(INFER_BIN) capture --project-root .
DUMP = $(INFER_BIN) debug --procedures --procedures-attributes -o
# $(1) prefixes the class directory, so that recipes that may run concurrently use their own
lib_javac = $(JAVAC) -g -d $(1)-lib-classes NativeMethods.java
app_javac = $(JAVAC) -g -cp $(CURDIR)/classes -d $(1)-app-classes NativeCaller.java
TARGET_ORDERS = merged-lib-app merged-app-lib single-lib-app single-app-lib
VERSION_ORDERS = versions-declared-client versions-client-declared \
  versions-own-elsewhere versions-elsewhere-own
# --merge-capture for each of the results directories infer-out-A, infer-out-B named by $(1) = A-B
merge_inputs = $(foreach t,$(subst -, ,$(1)),--merge-capture $$(realpath infer-out-$(t)))

.PHONY: test clean
test: attributes.test merged-attributes.test $(TARGET_ORDERS:=.test) $(VERSION_ORDERS:=.test) \
      recapture.test old-schema.test check.py check_targets.py check_versions.py
	python3 check.py attributes.test infer-out/report.json
	python3 check.py merged-attributes.test infer-out/report.json
	python3 check_targets.py app.test infer-out-merged-app-lib/report.json $(TARGET_ORDERS:=.test)
	python3 check_versions.py recapture.test
	cat old-schema.test

attributes.test: NativeMethods.java check.py $(INFER_BIN) $(MAKEFILE_LIST)
	$(INFER_BIN) --pulse-only --project-root . -o infer-out -- $(JAVAC) -g NativeMethods.java
	$(INFER_BIN) debug -o infer-out --procedures --procedures-attributes > $@

merged-attributes.test: attributes.test
	$(INFER_BIN) capture --project-root . -o infer-out-merged --merge-capture $$(realpath infer-out)
	$(INFER_BIN) debug -o infer-out-merged --procedures --procedures-attributes > $@

app.test: NativeMethods.java NativeCaller.java classpath/ClasspathDeclarations.java \
          $(INFER_BIN) $(MAKEFILE_LIST)
	$(JAVAC) -g -d classes NativeMethods.java classpath/ClasspathDeclarations.java
	$(CAPTURE) -o infer-out-lib -- $(call lib_javac,targets)
	$(CAPTURE) -o infer-out-app -- $(call app_javac,targets)
	$(DUMP) infer-out-app > $@

merged-lib-app.test: app.test
	$(CAPTURE) -o infer-out-merged-lib-app \
	  --merge-capture $$(realpath infer-out-lib) --merge-capture $$(realpath infer-out-app)
	$(DUMP) infer-out-merged-lib-app > $@

merged-app-lib.test: app.test
	$(CAPTURE) -o infer-out-merged-app-lib \
	  --merge-capture $$(realpath infer-out-app) --merge-capture $$(realpath infer-out-lib)
	$(DUMP) infer-out-merged-app-lib > $@
	$(INFER_BIN) analyze --pulse-only -o infer-out-merged-app-lib

single-lib-app.test: app.test
	$(CAPTURE) -o infer-out-single-lib-app -- $(call lib_javac,single-lib-app)
	$(CAPTURE) --continue -o infer-out-single-lib-app -- $(call app_javac,single-lib-app)
	$(DUMP) infer-out-single-lib-app > $@

single-app-lib.test: app.test
	$(CAPTURE) -o infer-out-single-app-lib -- $(call app_javac,single-app-lib)
	$(CAPTURE) --continue -o infer-out-single-app-lib -- $(call lib_javac,single-app-lib)
	$(DUMP) infer-out-single-app-lib > $@

# Two versions of one method in two targets, both ways round. Versioned: a native declaration in
# a captured target, and an annotated method in a dependency that VersionClient is compiled
# against. Reversed: an annotated native declaration captured with ReversedClient, and a plain
# method in a dependency that ElsewhereCaller is compiled against.
versions.test: $(wildcard versions/*.java versions/*/*.java) versions/taint.json \
               $(INFER_BIN) $(MAKEFILE_LIST)
	$(JAVAC) -g -d dependency-classes versions/dependency/*.java
	$(JAVAC) -g -d elsewhere-classes versions/elsewhere/Reversed.java
	$(CAPTURE) -o infer-out-declared -- \
	  $(JAVAC) -g -d declared-classes versions/declared/Versioned.java
	$(CAPTURE) -o infer-out-client -- \
	  $(JAVAC) -g -cp $(CURDIR)/dependency-classes -d client-classes versions/VersionClient.java
	$(CAPTURE) -o infer-out-own -- $(JAVAC) -g -cp $(CURDIR)/dependency-classes \
	  -d own-classes versions/own/Reversed.java versions/own/ReversedClient.java
	$(CAPTURE) -o infer-out-elsewhere -- \
	  $(JAVAC) -g -cp $(CURDIR)/elsewhere-classes -d caller-classes versions/ElsewhereCaller.java
	$(DUMP) infer-out-client > $@

$(VERSION_ORDERS:=.test): versions-%.test: versions.test
	$(CAPTURE) -o infer-out-versions-$* $(call merge_inputs,$*)
	$(DUMP) infer-out-versions-$* > $@
	$(INFER_BIN) analyze --pulse-only --pulse-taint-config versions/taint.json \
	  -o infer-out-versions-$*

# recaptured/Recaptured.java is captured, merged, then captured again in a second version that is
# merged with --continue: the newer capture of the file replaces the stored one
recapture.test: recapture/v1/Recaptured.java recapture/v2/Recaptured.java \
                $(INFER_BIN) $(MAKEFILE_LIST)
	$(MKDIR_P) recaptured
	$(COPY) recapture/v1/Recaptured.java recaptured/Recaptured.java
	$(CAPTURE) -o infer-out-recapture-v1 -- \
	  $(JAVAC) -g -d recapture-v1-classes recaptured/Recaptured.java
	$(CAPTURE) -o infer-out-recapture --merge-capture $$(realpath infer-out-recapture-v1)
	$(COPY) recapture/v2/Recaptured.java recaptured/Recaptured.java
	$(CAPTURE) -o infer-out-recapture-v2 -- \
	  $(JAVAC) -g -d recapture-v2-classes recaptured/Recaptured.java
	$(CAPTURE) --continue -o infer-out-recapture --merge-capture $$(realpath infer-out-recapture-v2)
	$(DUMP) infer-out-recapture > $@
	$(INFER_BIN) analyze --pulse-only -o infer-out-recapture

old-schema.test: app.test check_old_schema.py
	python3 check_old_schema.py $(INFER_BIN) > $@

clean:
	$(REMOVE_DIR) infer-out infer-out-* *-classes classes recaptured codetoanalyze *.test \
	  old-schema-files.txt
