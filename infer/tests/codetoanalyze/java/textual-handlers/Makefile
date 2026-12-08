# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Java exception handlers survive the Textual round trip: the re-captured export reports what the
# native capture reports.

TESTS_DIR = ../../..
SOURCES = FloatHandler.java
NATIVE_CAPTURE = $(JAVAC) $(JAVAC_FLAGS) $(SOURCES)

include $(TESTS_DIR)/roundtrip-locations.make
