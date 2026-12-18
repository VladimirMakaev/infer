# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

TESTS_DIR = ../../..

# The issues a file-wide checker finds in one file are stored together. When they are too big to
# store they are dropped and the analysis goes on; storing them used to abort it.

CLANG_OPTIONS = -x c++ -std=c++17 -c
INFER_OPTIONS = \
  --racerd-only --pulse --debug-exceptions --project-root $(TESTS_DIR) \
  --sqlite-max-blob-size 40000 \

INFERPRINT_OPTIONS = --issues-tests

SOURCES = $(wildcard *.cpp)

include $(TESTS_DIR)/clang.make

infer-out/report.json: $(MAKEFILE_LIST)
