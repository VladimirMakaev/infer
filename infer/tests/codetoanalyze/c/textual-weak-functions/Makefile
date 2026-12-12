# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# A function whose address is taken or tested, such as a weak function, survives the Textual round
# trip with its prototype: the re-captured program reports what the native capture reports.

TESTS_DIR = ../../..
SOURCES = weak_functions.c
NATIVE_CAPTURE = clang -c weak_functions.c

include $(TESTS_DIR)/roundtrip-locations.make
