#!/usr/bin/env python3

# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Liveness reports an unused local built by a default constructor that only builds a value, as the
# translation unit declaring the local sees the constructor and its class. The decision belongs to
# the procedure declaring the local, so an incremental analysis must report what an analysis from
# scratch reports whenever the changed files index lists the edited files and the translation
# units including an edited header, as for any change of code in a header, and a change of the
# decision alone must not drop the results of the callers. The results must not depend on the
# order of the captures either. The residual scenarios document the limitation: with an index that
# lists a header but not the units including it, an edit that only preprocessing shows is missed.
#
# An incremental scenario analyzes the first version of the sources, writes the second version,
# compiles again the files a build would, and analyzes incrementally in the same results directory
# with the changed files index. It also analyzes the second version from scratch. Some scenarios
# capture through a compilation database, or capture and analyze with separate commands, or
# restrict the analysis with a files to analyze index. An order scenario captures off.cpp and
# on.cpp, which include both.h, in a given order, then analyzes them. Each run writes
# <scenario>.<run>.exp.test.

import json
import os
import shutil
import subprocess

INFER = os.environ["INFER_BIN"]
ROOT = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.join(ROOT, "src")
CLANG = ["clang", "-x", "c++", "-std=c++17", "-DENABLE_EVENT=0", "-c"]

# The versions of the sources, as the files of this directory to copy into src/. The constructor
# is defined in owner.cpp, or in item.h for the inline versions.
DECLARED = {"item.h": "versions/declared/item.h", "caller.cpp": "caller.cpp"}

# the versions of the sources whose constructor is defined in the header
INLINE_CONDITIONAL = {
    "item.h": "versions/inline_conditional/item.h",
    "owner.cpp": "versions/events/owner.cpp",
    "caller.cpp": "caller.cpp",
}
INLINE_BLANK = {**INLINE_CONDITIONAL, "item.h": "versions/inline_blank/item.h"}
DETAIL = {"caller.cpp": "versions/extensionless/caller.cpp"}
# the constructor of leaf.cpp declares a local of a local class whose constructor changes
WRAPPED = {"common.h": "versions/wrapped/common.h", "outer.cpp": "versions/wrapped/outer.cpp"}
LEAF_BLANK = {**WRAPPED, "leaf.cpp": "versions/leaf_blank/leaf.cpp"}
LEAF_CONDITIONAL = {**WRAPPED, "leaf.cpp": "versions/leaf_conditional/leaf.cpp"}

# name, first version, second version, changed files index, options: "edit_caller" when caller.cpp
# is edited too, "recompiled" for the files compiled again when not all, "compdb" to capture
# through a compilation database, "split" to capture and analyze with separate commands,
# "analyzed" for a files to analyze index, "residual" when the incremental results are expected to
# differ (<name>.incremental.exp)
INCREMENTAL = [
    # the body of a constructor defined in another file changes
    (
        "body",
        {**DECLARED, "owner.cpp": "versions/counting/owner.cpp"},
        {"owner.cpp": "versions/writing/owner.cpp"},
        ["owner.cpp", "caller.cpp"],
        {"edit_caller": True},
    ),
    # only the source between its braces changes: the caller does not see it either way
    (
        "flag_forward",
        {**DECLARED, "owner.cpp": "versions/conditional/owner.cpp"},
        {"owner.cpp": "versions/blank/owner.cpp"},
        ["owner.cpp", "caller.cpp"],
        {"edit_caller": True},
    ),
    (
        "flag_reverse",
        {**DECLARED, "owner.cpp": "versions/blank/owner.cpp"},
        {"owner.cpp": "versions/conditional/owner.cpp"},
        ["owner.cpp", "caller.cpp"],
        {"edit_caller": True},
    ),
    # the same with only owner.cpp edited and compiled again, also with a files to analyze index or
    # separate capture and analysis commands
    (
        "owner_forward",
        {**DECLARED, "owner.cpp": "versions/conditional/owner.cpp"},
        {"owner.cpp": "versions/blank/owner.cpp"},
        ["owner.cpp"],
        {"recompiled": ["owner.cpp"]},
    ),
    (
        "owner_reverse",
        {**DECLARED, "owner.cpp": "versions/blank/owner.cpp"},
        {"owner.cpp": "versions/conditional/owner.cpp"},
        ["owner.cpp"],
        {"recompiled": ["owner.cpp"]},
    ),
    (
        "owner_analyzed",
        {**DECLARED, "owner.cpp": "versions/blank/owner.cpp"},
        {"owner.cpp": "versions/conditional/owner.cpp"},
        ["owner.cpp"],
        {"recompiled": ["owner.cpp"], "analyzed": ["owner.cpp"]},
    ),
    (
        "owner_split",
        {**DECLARED, "owner.cpp": "versions/blank/owner.cpp"},
        {"owner.cpp": "versions/conditional/owner.cpp"},
        ["owner.cpp"],
        {"recompiled": ["owner.cpp"], "split": True},
    ),
    # the header changes: the class has a member only when ENABLE_EVENT is set
    (
        "header_forward",
        {
            "item.h": "versions/member_conditional/item.h",
            "owner.cpp": "versions/defined/owner.cpp",
            "caller.cpp": "caller.cpp",
        },
        {"item.h": "versions/member_blank/item.h"},
        ["item.h", "owner.cpp", "caller.cpp"],
        {},
    ),
    (
        "header_reverse",
        {
            "item.h": "versions/member_blank/item.h",
            "owner.cpp": "versions/defined/owner.cpp",
            "caller.cpp": "caller.cpp",
        },
        {"item.h": "versions/member_conditional/item.h"},
        ["item.h", "owner.cpp", "caller.cpp"],
        {},
    ),
    # the header changes, which defines the constructor, also through separate capture and
    # analysis commands
    (
        "inline_forward",
        INLINE_CONDITIONAL,
        {"item.h": "versions/inline_blank/item.h"},
        ["item.h", "owner.cpp", "caller.cpp"],
        {},
    ),
    (
        "inline_reverse",
        INLINE_BLANK,
        {"item.h": "versions/inline_conditional/item.h"},
        ["item.h", "owner.cpp", "caller.cpp"],
        {},
    ),
    (
        "split_forward",
        INLINE_CONDITIONAL,
        {"item.h": "versions/inline_blank/item.h"},
        ["item.h", "owner.cpp", "caller.cpp"],
        {"split": True},
    ),
    (
        "split_reverse",
        INLINE_BLANK,
        {"item.h": "versions/inline_conditional/item.h"},
        ["item.h", "owner.cpp", "caller.cpp"],
        {"split": True},
    ),
    # the same through a compilation database, which only knows caller.cpp, also for a header
    # without an extension
    (
        "compdb_forward",
        {"item.h": "versions/inline_conditional/item.h", "caller.cpp": "caller.cpp"},
        {"item.h": "versions/inline_blank/item.h"},
        ["item.h", "caller.cpp"],
        {"compdb": True},
    ),
    (
        "compdb_reverse",
        {"item.h": "versions/inline_blank/item.h", "caller.cpp": "caller.cpp"},
        {"item.h": "versions/inline_conditional/item.h"},
        ["item.h", "caller.cpp"],
        {"compdb": True},
    ),
    (
        "extensionless_forward",
        {**DETAIL, "detail": "versions/inline_conditional/item.h"},
        {"detail": "versions/inline_blank/item.h"},
        ["detail", "caller.cpp"],
        {"compdb": True},
    ),
    (
        "extensionless_reverse",
        {**DETAIL, "detail": "versions/inline_blank/item.h"},
        {"detail": "versions/inline_conditional/item.h"},
        ["detail", "caller.cpp"],
        {"compdb": True},
    ),
    # only whether a local is a value construction changes in leaf.cpp: the dead stores of the
    # unchanged caller in outer.cpp stay, whatever the mode
    (
        "wrapped_forward",
        LEAF_BLANK,
        {"leaf.cpp": "versions/leaf_conditional/leaf.cpp"},
        ["leaf.cpp"],
        {"recompiled": ["leaf.cpp"]},
    ),
    (
        "wrapped_reverse",
        LEAF_CONDITIONAL,
        {"leaf.cpp": "versions/leaf_blank/leaf.cpp"},
        ["leaf.cpp"],
        {"recompiled": ["leaf.cpp"]},
    ),
    (
        "wrapped_analyzed",
        LEAF_BLANK,
        {"leaf.cpp": "versions/leaf_conditional/leaf.cpp"},
        ["leaf.cpp"],
        {"recompiled": ["leaf.cpp"], "analyzed": ["leaf.cpp"]},
    ),
    (
        "wrapped_analyzed_reverse",
        LEAF_CONDITIONAL,
        {"leaf.cpp": "versions/leaf_blank/leaf.cpp"},
        ["leaf.cpp"],
        {"recompiled": ["leaf.cpp"], "analyzed": ["leaf.cpp"]},
    ),
    (
        "wrapped_split",
        LEAF_BLANK,
        {"leaf.cpp": "versions/leaf_conditional/leaf.cpp"},
        ["leaf.cpp"],
        {"recompiled": ["leaf.cpp"], "split": True},
    ),
    (
        "wrapped_split_reverse",
        LEAF_CONDITIONAL,
        {"leaf.cpp": "versions/leaf_blank/leaf.cpp"},
        ["leaf.cpp"],
        {"recompiled": ["leaf.cpp"], "split": True},
    ),
    # limitation: the index lists the edited header only, and the compilation database selects
    # nothing to capture again
    (
        "residual_forward",
        {**DETAIL, "detail": "versions/inline_conditional/item.h"},
        {"detail": "versions/inline_blank/item.h"},
        ["detail"],
        {"compdb": True, "residual": True},
    ),
    (
        "residual_reverse",
        {**DETAIL, "detail": "versions/inline_blank/item.h"},
        {"detail": "versions/inline_conditional/item.h"},
        ["detail"],
        {"compdb": True, "residual": True},
    ),
    # a macro of the header adds a procedure to the unchanged caller
    (
        "macro_procedure",
        {"item.h": "versions/macro_empty/item.h", "caller.cpp": "versions/macro/caller.cpp"},
        {"item.h": "versions/macro_procedure/item.h"},
        ["item.h", "caller.cpp"],
        {},
    ),
]

ORDERS = [("order_off_on", ["off.cpp", "on.cpp"]), ("order_on_off", ["on.cpp", "off.cpp"])]


def infer(args):
    subprocess.run([INFER] + args, cwd=ROOT, check=True, stdout=subprocess.DEVNULL)


def write_sources(version):
    for name, source in version.items():
        shutil.copy(os.path.join(ROOT, source), os.path.join(SRC, name))


def fresh(*paths):
    for path in paths:
        shutil.rmtree(os.path.join(ROOT, path), ignore_errors=True)


def report(results_dir, output):
    infer(["report", "-q", "--results-dir", results_dir, "--issues-tests", output])


def write_compilation_database(units):
    commands = [
        {"directory": ROOT, "file": unit, "arguments": CLANG + [unit, "-o", f"{unit}.o"]}
        for unit in units
    ]
    path = os.path.join(SRC, "compile_commands.json")
    with open(path, "w") as database:
        json.dump(commands, database)
    return path


def write_index(name, files):
    index = os.path.join(SRC, name)
    with open(index, "w") as index_file:
        index_file.writelines(f"src/{file}\n" for file in files)
    return index


def run_incremental(name, first, second, changed, options):
    results_dir = f"infer-out-{name}"
    clean_dir = f"infer-out-{name}-clean"
    fresh("src", results_dir, clean_dir)
    os.mkdir(SRC)
    units = [f"src/{unit}" for unit in sorted(first) if unit.endswith(".cpp")]
    recompiled = [f"src/{unit}" for unit in options.get("recompiled", [])] or units
    analysis = ["--liveness-only", "--no-progress-bar", "-j", "1"]

    def capture(results, compiled, *extra):
        if options.get("compdb"):
            database = write_compilation_database(compiled)
            infer(analysis + ["-o", results] + list(extra) + ["--compilation-database", database])
        else:
            infer(analysis + ["-o", results] + list(extra) + ["--"] + CLANG + compiled)

    write_sources(first)
    capture(results_dir, units)
    write_sources(second)
    if options.get("edit_caller"):
        with open(os.path.join(SRC, "caller.cpp"), "a") as caller:
            caller.write("// edited\n")
    incremental = [
        "--incremental-analysis",
        "--changed-files-index",
        write_index("changed_files.txt", changed),
    ]
    if "analyzed" in options:
        incremental += [
            "--files-to-analyze-index",
            write_index("files_to_analyze.txt", options["analyzed"]),
        ]
    if options.get("split"):
        infer(
            ["capture", "--no-progress-bar", "-o", results_dir]
            + incremental
            + ["--"]
            + CLANG
            + recompiled
        )
        infer(["analyze"] + analysis + ["-o", results_dir] + incremental)
    else:
        capture(results_dir, recompiled, *incremental)
    capture(clean_dir, units)
    report(results_dir, f"{name}.incremental.exp.test")
    report(clean_dir, f"{name}.clean.exp.test")


def run_order(name, units):
    results_dir = f"infer-out-{name}"
    fresh("src", results_dir)
    os.mkdir(SRC)
    write_sources({source: source for source in ["both.h", "off.cpp", "on.cpp"]})
    for position, unit in enumerate(units):
        cont = ["--continue"] if position > 0 else []
        infer(
            ["capture", "--no-progress-bar", "-o", results_dir]
            + cont
            + ["--"]
            + CLANG
            + [f"src/{unit}"]
        )
    infer(["analyze", "--liveness-only", "--no-progress-bar", "-j", "1", "-o", results_dir])
    report(results_dir, f"{name}.exp.test")


def main():
    for scenario in INCREMENTAL:
        run_incremental(*scenario)
    for scenario in ORDERS:
        run_order(*scenario)


if __name__ == "__main__":
    main()
