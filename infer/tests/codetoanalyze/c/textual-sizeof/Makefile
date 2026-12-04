# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# A malloc(sizeof(T)) survives the Textual round trip: the re-captured program reports what the
# native capture reports.

TESTS_DIR = ../../..
SOURCES = sizeof.c
NATIVE_CAPTURE = clang -c sizeof.c

include $(TESTS_DIR)/roundtrip-locations.make
