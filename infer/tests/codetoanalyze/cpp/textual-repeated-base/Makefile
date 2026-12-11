# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# A file with a class that inherits the same base twice survives the Textual round trip, so the
# callers of its procedures in other files see them as natively: the re-captured program reports
# what the native capture reports.

TESTS_DIR = ../../..
SOURCES = repeated_base.cpp caller.cpp
NATIVE_CAPTURE = clang -x c++ -std=c++17 -c repeated_base.cpp caller.cpp

include $(TESTS_DIR)/roundtrip-locations.make
