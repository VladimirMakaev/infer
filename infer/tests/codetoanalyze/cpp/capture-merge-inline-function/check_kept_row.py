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
check_inputs makes sure that nothing else would choose the same rows: the attributes of the two
definitions differ but have the same length, and for one procedure the row with the smaller
attributes has the greater control-flow graph and other callees.

Each combined capture, made of the captures of each file in the order given in COMBINED, must hold
exactly the rows of its inputs and, for a procedure both inputs define, the whole row (attributes,
control-flow graph and callees) of the input whose attributes are greater. The combined captures:
- one.cpp and two.cpp captured together, one after the other, in both orders;
- the captures of one.cpp and of two.cpp merged, in both orders;
- the capture of two.cpp merged with a capture of one.cpp made after it, so that keeping the
  input captured last does not pass either.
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


def check_inputs(inputs):
    """The captures of each file must make the attributes, and only them, decide."""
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
    # SQLite orders blobs as Python orders bytes
    if not any((one[u][0] > two[u][0]) != (one[u][1] > two[u][1]) for u in shared):
        raise Failure("the greater attributes always come with the greater control-flow graph")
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


def merge(infer, project_root, inputs, out):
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
