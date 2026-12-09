# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The reports in the methods of a class template specialization, and in their callers, survive the
# Textual round trip, as does the union-ness of a union template specialization: the re-captured
# program reports what the native capture reports.

TESTS_DIR = ../../..
SOURCES = empty_spec.cpp negative_arg.cpp union_spec.cpp
NATIVE_CAPTURE = clang -x c++ -std=c++17 -c empty_spec.cpp negative_arg.cpp union_spec.cpp

include $(TESTS_DIR)/roundtrip-locations.make
