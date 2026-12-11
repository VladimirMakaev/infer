# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# The Textual round trip keeps the structs that the fields of the declared structs have as types:
# Inferbo types a path through them, and the re-captured program reports what the native capture
# reports.

TESTS_DIR = ../../..
SOURCES = field_types.cpp field_types.h
NATIVE_CAPTURE = clang -x c++ -std=c++17 -c field_types.cpp
ANALYSIS = --bufferoverrun-only --no-filtering --no-progress-bar --project-root $(TESTS_DIR)

include $(TESTS_DIR)/roundtrip-locations.make
