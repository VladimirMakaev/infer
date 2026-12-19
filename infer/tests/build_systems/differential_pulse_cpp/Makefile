# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# E2E test for the differential of Pulse reports whose messages read the same. The two versions
# of the file have the same name: reports are matched on the base name of their file.

TESTS_DIR = ../..
SOURCES = src/current/two_calls.cpp src/previous/two_calls.cpp
CLEAN_EXTRA = two_calls.o
# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c
include $(TESTS_DIR)/differential.make

$(CURRENT_REPORT) $(PREVIOUS_REPORT): $(CLANG_DEPS)

$(CURRENT_REPORT):
	$(QUIET)$(call silent_on_success,Testing Pulse Differential: current,\
	$(INFER_BIN) --pulse-only -o $(CURRENT_DIR) -- clang $(CLANG_OPTIONS) src/current/two_calls.cpp)

$(PREVIOUS_REPORT):
	$(QUIET)$(call silent_on_success,Testing Pulse Differential: previous,\
	$(INFER_BIN) --pulse-only -o $(PREVIOUS_DIR) -- clang $(CLANG_OPTIONS) src/previous/two_calls.cpp)
