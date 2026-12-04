#!/usr/bin/env python3

# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# For each scenario: analyze the first version of the constructor, replace it with the second one,
# touch the caller, analyze again incrementally in the same results directory, and analyze the
# second version from scratch. Writes <scenario>.incremental.exp.test and <scenario>.clean.exp.test.

import os
import shutil
import subprocess

INFER = os.environ["INFER_BIN"]
ROOT = os.path.dirname(os.path.abspath(__file__))
OPTIONS = ["--liveness-only", "--no-progress-bar", "-j", "1"]
COMPILE = ["--", "clang", "-x", "c++", "-std=c++14", "-DENABLE_EVENT=0", "-c"]
SOURCES = ["src/caller.cpp", "src/item.cpp"]

# name, first constructor, second constructor
SCENARIOS = [
    # the body changes
    ("body", "counting", "writing"),
    # only the source between the braces changes, the CFG does not
    ("flag_forward", "conditional", "blank"),
    ("flag_reverse", "blank", "conditional"),
]


def run(args):
    subprocess.run([INFER] + args, cwd=ROOT, check=True, stdout=subprocess.DEVNULL)


def analyze(results_dir, *extra):
    run(OPTIONS + ["-o", results_dir] + list(extra) + COMPILE + SOURCES)


def report(results_dir, output):
    run(["report", "-q", "--results-dir", results_dir, "--issues-tests", output])


def put_constructor(variant):
    shutil.copy(os.path.join(ROOT, "ctors", variant, "item.cpp"), os.path.join(ROOT, "src"))


def main():
    for name, first, second in SCENARIOS:
        src = os.path.join(ROOT, "src")
        shutil.rmtree(src, ignore_errors=True)
        os.mkdir(src)
        for header_or_caller in ["item.h", "caller.cpp"]:
            shutil.copy(os.path.join(ROOT, header_or_caller), src)
        incremental = f"infer-out-{name}"
        clean = f"infer-out-{name}-clean"
        for results_dir in [incremental, clean]:
            shutil.rmtree(os.path.join(ROOT, results_dir), ignore_errors=True)
        put_constructor(first)
        analyze(incremental)
        put_constructor(second)
        with open(os.path.join(src, "caller.cpp"), "a") as caller:
            caller.write("// edited\n")
        analyze(incremental, "--incremental-analysis", "--changed-files-index", "changed_files.txt")
        analyze(clean)
        report(incremental, f"{name}.incremental.exp.test")
        report(clean, f"{name}.clean.exp.test")


if __name__ == "__main__":
    main()
