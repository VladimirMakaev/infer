# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..
SOURCES = locations.cpp locations.h instantiations.cpp instantiations_macros.h
NATIVE_CAPTURE = clang -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ \
  -c locations.cpp instantiations.cpp

include $(TESTS_DIR)/roundtrip-locations.make
