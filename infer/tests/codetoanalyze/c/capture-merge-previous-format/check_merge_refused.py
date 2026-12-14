#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that --merge-capture refuses a capture of the previous capture.db format.

The build before this one stored source_files.target; this one stores a value of another type in
source_files.target_v2, and the rename is the only difference between the two formats. Renaming
the column of a fresh capture back therefore gives a capture of the previous format without
needing the previous build.

1. Control: the capture, unchanged, merges (exit code 0) and its rows reach the merged capture.db.
2. The same capture with the column renamed back: the merge exits non-zero and the merged
   capture.db holds no procedure and no source file, with and without --keep-going.
"""

import argparse
import shutil
import sqlite3
import subprocess
import sys
from pathlib import Path


def rows(results_dir):
    """(procedures, source_files) in a results directory's capture.db; (0, 0) when it has none."""
    db_path = results_dir / "capture.db"
    if not db_path.exists():
        return (0, 0)
    db = sqlite3.connect(str(db_path))
    try:
        counts = []
        for table in ("procedures", "source_files"):
            exists = db.execute(
                "SELECT count(*) FROM sqlite_master WHERE type = 'table' AND name = ?", (table,)
            ).fetchone()[0]
            count = db.execute(f"SELECT count(*) FROM {table}").fetchone()[0] if exists else 0
            counts.append(count)
        return tuple(counts)
    finally:
        db.close()


def source_file_columns(db_path):
    db = sqlite3.connect(str(db_path))
    try:
        return [row[1] for row in db.execute("PRAGMA table_info(source_files)")]
    finally:
        db.close()


def merge(infer, project_root, capture, out, extra=()):
    if out.exists():
        shutil.rmtree(out)
    return subprocess.run(
        [
            str(infer),
            "capture",
            *extra,
            "--project-root",
            str(project_root),
            "--results-dir",
            str(out),
            "--merge-capture",
            str(capture.resolve()),
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )


def fail(message, run=None):
    print(message, file=sys.stderr)
    if run is not None:
        print(run.stdout, file=sys.stderr)
    return 1


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--project-root", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--control", required=True, type=Path)
    parser.add_argument("--refused", required=True, type=Path)
    args = parser.parse_args()

    captured = rows(args.capture)
    if captured[0] == 0 or captured[1] == 0:
        return fail(f"{args.capture}: expected procedures and source files, got {captured}")

    control = merge(args.infer, args.project_root, args.capture, args.control)
    if control.returncode != 0:
        return fail(f"control: the unchanged capture's merge exited {control.returncode}", control)
    if rows(args.control) != captured:
        return fail(f"control: merged {rows(args.control)} rows, the capture holds {captured}")

    db_path = args.capture / "capture.db"
    db = sqlite3.connect(str(db_path))
    db.execute("ALTER TABLE source_files RENAME COLUMN target_v2 TO target")
    db.commit()
    db.close()
    columns = source_file_columns(db_path)
    if "target" not in columns or "target_v2" in columns:
        return fail(f"{db_path}: expected the previous format's columns, got {columns}")

    # the error invites a retry with --keep-going, so that must not get the capture merged either
    for extra in ([], ["--keep-going"]):
        refused = merge(args.infer, args.project_root, args.capture, args.refused, extra)
        what = " ".join(["a capture of the previous format"] + extra)
        if refused.returncode == 0:
            return fail(f"{what} was merged (exit code 0)", refused)
        if rows(args.refused) != (0, 0):
            return fail(f"{what} left {rows(args.refused)} rows", refused)
        print(f"{what}: exit code {refused.returncode}, 0 rows merged")
    print(f"control: exit code 0, {captured} rows merged")
    return 0


if __name__ == "__main__":
    sys.exit(main())
