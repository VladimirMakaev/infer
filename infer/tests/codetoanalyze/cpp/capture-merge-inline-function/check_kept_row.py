#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that every way of capturing one.cpp and two.cpp keeps the same rows.

The shared_ functions of shared.h are defined in both files, and capture.db keeps one row per
procedure. Storing a second definition into a capture and merging captures with --merge-capture
choose that row by the same rule: a row with a control-flow graph wins, then the row with the
greater attributes. Here both definitions have a control-flow graph, so the attributes decide.
With the orders in COMBINED, check_inputs makes sure that some rules other than this one keep
other rows in at least one combined capture: choosing the greater control-flow graph or callees,
the longer attributes, or the first or the last input. The attributes of the two definitions
differ but have the same length, and for one procedure the row with the greater attributes has the
strictly smaller control-flow graph and callees. Other rules keep the same rows here, such as
choosing the smaller callees, then the greater attributes, or the file whose name sorts last.

Each combined capture, made of the captures of each file in the order given in COMBINED, must hold
exactly the rows of its inputs and, for a procedure both inputs define, the whole row (attributes,
control-flow graph and callees) of the input whose attributes are greater. The combined captures:
- one.cpp and two.cpp captured together, one after the other, in both orders;
- the captures of one.cpp and of two.cpp merged, in both orders;
- the capture of two.cpp merged with a capture of one.cpp made after it, so that keeping the
  input captured last does not pass either.

Each merge goes into a directory of this test's own, an infer-out-merged* directory next to this
file, which is deleted first. Before anything is deleted, every destination is checked: the test
directory, one of its ancestors, an input capture or any other directory is refused.
"""

import argparse
import shutil
import sqlite3
import subprocess
import sys
from pathlib import Path

INPUTS = ["one", "two", "one-later"]
# the inputs of each combined capture, in the order they are stored or merged
COMBINED = {
    "together": ["one", "two"],
    "reversed": ["two", "one"],
    "merged": ["one", "two"],
    "merged-reversed": ["two", "one"],
    "merged-later": ["two", "one-later"],
}
MERGED = ["merged", "merged-reversed", "merged-later"]
COLUMNS = ["attributes", "control-flow graph", "callees"]
TEST_DIR = Path(__file__).resolve().parent
MERGED_PREFIX = "infer-out-merged"


class Failure(Exception):
    pass


def procedures(results_dir):
    """{proc_uid: (proc_attributes, cfg, callees)} of the capture in a results directory."""
    db = sqlite3.connect(f"file:{Path(results_dir) / 'capture.db'}?mode=ro", uri=True)
    try:
        query = "SELECT proc_uid, proc_attributes, cfg, callees FROM procedures"
        return {proc_uid: tuple(row) for proc_uid, *row in db.execute(query)}
    finally:
        db.close()


def inverted(row, other, column):
    """Of two rows with different attributes, whether the one with the greater attributes has the
    strictly smaller value in column. SQLite orders blobs as Python orders bytes."""
    greater, smaller = (row, other) if row[0] > other[0] else (other, row)
    return greater[column] < smaller[column]


def check_inputs(inputs):
    """The captures of each file must make the attributes decide, not the other columns, their
    lengths or the order of the inputs."""
    one, two = inputs["one"], inputs["two"]
    shared = one.keys() & two.keys()
    if not shared or not one.keys() - shared or not two.keys() - shared:
        raise Failure(f"expected shared and own procedures, got {sorted(one)}, {sorted(two)}")
    if inputs["one-later"].keys() != one.keys():
        raise Failure("the two captures of one.cpp hold different procedures")
    for name, rows in inputs.items():
        for proc_uid, (_, cfg, _) in rows.items():
            if cfg is None:
                raise Failure(f"{name}: {proc_uid} has no control-flow graph")
    for name in ["one", "one-later"]:
        for proc_uid in shared:
            attributes, other = inputs[name][proc_uid][0], two[proc_uid][0]
            if attributes == other or len(attributes) != len(other):
                raise Failure(f"{proc_uid}: {name} and two do not hold different attributes of "
                              "the same length, so the attributes are not what decides")
        for column in [1, 2]:
            if not any(inverted(inputs[name][u], two[u], column) for u in shared):
                raise Failure(f"{name} and two: no shared procedure whose greater attributes come "
                              f"with the strictly smaller {COLUMNS[column]}")
    if not any(one[u][2] != two[u][2] for u in shared):
        raise Failure("the shared procedures have the same callees in both files")


def expected(inputs, names):
    rows = {}
    for name in names:
        for proc_uid, row in inputs[name].items():
            if proc_uid not in rows or row[0] > rows[proc_uid][0]:
                rows[proc_uid] = row
    return rows


def origin(row, proc_uid, inputs, names):
    """Which input each column of a row comes from."""
    holders = [name for name in names if proc_uid in inputs[name]]
    sources = []
    for index, (column, value) in enumerate(zip(COLUMNS, row)):
        found = [name for name in holders if inputs[name][proc_uid][index] == value]
        sources.append(f"{column} from {' or '.join(found) or 'no input'}")
    return ", ".join(sources)


def check_combined(name, actual, inputs):
    names = COMBINED[name]
    want = expected(inputs, names)
    if actual.keys() != want.keys():
        raise Failure(f"{name}: holds {sorted(actual)}, expected {sorted(want)}")
    for proc_uid, row in sorted(want.items()):
        if actual[proc_uid] != row:
            raise Failure(
                f"{name}: {proc_uid} is not the row of the input with the greater attributes: "
                + origin(actual[proc_uid], proc_uid, inputs, names)
            )


def check_destinations(destinations, captures):
    """The real paths of the merge destinations, each an infer-out-merged* directory of the test
    directory that is no input capture; refuses any other destination."""
    reals = []
    captures = [capture.resolve() for capture in captures]
    for out in destinations:
        real = out.resolve()
        refused = f"refusing to merge into {out}, which"
        if real == TEST_DIR or real in TEST_DIR.parents:
            raise Failure(f"{refused} is the test directory or an ancestor of it")
        if any(real == capture or real in capture.parents for capture in captures):
            raise Failure(f"{refused} is or holds an input capture")
        if real.parent != TEST_DIR or not real.name.startswith(MERGED_PREFIX):
            raise Failure(f"{refused} is not an {MERGED_PREFIX}* directory of {TEST_DIR}")
        if real in reals:
            raise Failure(f"{refused} is the destination of another merge")
        reals.append(real)
    return reals


def merge(infer, project_root, inputs, out):
    """Merge the inputs into out, an accepted destination, which is deleted first."""
    if out.exists():
        shutil.rmtree(out)
    merge_args = []
    for results_dir in inputs:
        merge_args += ["--merge-capture", str(results_dir.resolve())]
    args = ["capture", "--project-root", str(project_root), "--results-dir", str(out)]
    result = subprocess.run(
        [str(infer), *args, *merge_args],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    if result.returncode != 0:
        raise Failure(f"merging into {out} exited {result.returncode}\n{result.stdout}")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--project-root", required=True, type=Path)
    for name in INPUTS + list(COMBINED):
        parser.add_argument(f"--{name}", required=True, type=Path)
    args = parser.parse_args()
    dirs = {name: getattr(args, name.replace("-", "_")) for name in INPUTS + list(COMBINED)}
    try:
        captures = [dirs[name] for name in dirs if name not in MERGED]
        destinations = check_destinations([dirs[name] for name in MERGED], captures)
        dirs.update(zip(MERGED, destinations))
        inputs = {name: procedures(dirs[name]) for name in INPUTS}
        check_inputs(inputs)
        for name in MERGED:
            merge(args.infer, args.project_root, [dirs[i] for i in COMBINED[name]], dirs[name])
        for name in COMBINED:
            check_combined(name, procedures(dirs[name]), inputs)
            print(f"{name}: the rows of {' and '.join(COMBINED[name])}, the greater ones kept")
    except Failure as failure:
        print(failure, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
