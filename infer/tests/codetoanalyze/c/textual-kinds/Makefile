# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Integer and float kinds survive the Textual round trip: the re-captured program reports what the
# native one reports, so a guard that an unsigned value makes impossible stays impossible.

TESTS_DIR = ../../..
SOURCES = kinds.c
NATIVE_CAPTURE = clang -c kinds.c

include $(TESTS_DIR)/roundtrip-locations.make
