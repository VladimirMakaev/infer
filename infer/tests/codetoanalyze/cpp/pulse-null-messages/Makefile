# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# see explanations in cpp/pulse/Makefile for the custom isystem
CLANG_OPTIONS = -x c++ -std=c++17 -nostdinc++ -isystem$(CLANG_INCLUDES)/c++/v1/ -c

# the messages of the null cases of models: _Nullable returns and the nullable-return list, which
# build_systems/pulse_messages_cpp does not set, and malloc
INFER_OPTIONS = \
  --pulse-only --debug-exceptions --no-pulse-force-continue --pulse-nullability-annotations \
  --pulse-model-return-nullable nullable_list_ --project-root $(TESTS_DIR)

INFERPRINT_OPTIONS = \
  --issues-tests-fields file,procedure,line,column,severity,bug_type,qualifier \
  --issues-tests

SOURCES = $(wildcard *.cpp)

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
