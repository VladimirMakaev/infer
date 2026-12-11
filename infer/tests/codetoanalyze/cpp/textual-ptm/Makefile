# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# A procedure that takes a pointer to member survives the Textual round trip: the re-captured
# program reports what the native capture reports.

TESTS_DIR = ../../..
SOURCES = ptm.cpp
NATIVE_CAPTURE = clang -x c++ -std=c++17 -c ptm.cpp

include $(TESTS_DIR)/roundtrip-locations.make
