# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# C++ names Textual cannot write as plain identifiers (an operator, a template instance, a local
# named like an SSA identifier) survive the round trip: the re-captured program reports the same
# procedures as the native one. (Methods, destructors included, still come back without their
# class, which is a separate issue; the unit tests cover the destructor name itself.)

TESTS_DIR = ../../..
SOURCES = names.cpp
NATIVE_CAPTURE = clang -x c++ -std=c++17 -c names.cpp

include $(TESTS_DIR)/roundtrip-locations.make
