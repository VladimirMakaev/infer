# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c

# the point of this directory: Pulse's ordinary reporting. The other suites run with
# --debug-exceptions, which implies --no-filtering, so they also show what ordinary runs
# filter out, e.g. a callee's COMPARED_TO_NULL_AND_DEREFERENCED; a path whose only ordinary
# diagnostic is the caller's must keep it.
INFER_OPTIONS = --pulse-only --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.cpp)

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
