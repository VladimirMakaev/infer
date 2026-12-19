#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that a capture whose capture.db path is too long for SQLite can be merged and extracted,
and is left as it was.

SQLite cannot open a path longer than about 500 characters, so infer attaches such a database
through a symbolic link to its directory, made for the occasion in the results directory's tmp/.
The capture is copied to a directory whose capture.db path is 659 characters long, then:

1. --merge-capture of it exits 0 and merges all its rows;
2. debug --extract-capture-from it, for its one source file, exits 0 and extracts all its rows;
3. --merge-capture of such a copy in a format this infer refuses (the previous columns, or no
   recorded format version) exits non-zero and merges no row.

After each, the copy still holds its capture.db with all its rows, and the results directory
holds no symbolic link.
"""

import argparse
import os
import shutil
import sqlite3
import subprocess
import sys
from pathlib import Path

from check_merge_refused import fail, merge, rows

DB_PATH_LENGTH = 659


def long_directory(parent):
    """A directory below [parent] whose capture.db path is [DB_PATH_LENGTH] characters long."""
    directory = parent.resolve()
    missing = DB_PATH_LENGTH - len(str(directory / "capture.db"))
    while missing > 250:
        directory = directory / ("d" * 200)
        missing -= 201
    if missing >= 2:
        directory = directory / ("d" * (missing - 1))
    return directory


def links(results_dir):
    found = []
    for root, dirs, files in os.walk(results_dir):
        paths = [os.path.join(root, name) for name in dirs + files]
        found += [path for path in paths if os.path.islink(path)]
    return found


def check_left_as_it_was(what, run, out, capture, alias, captured):
    db_path = capture / "capture.db"
    if not db_path.exists():
        return fail(f"{what}: {db_path} was deleted", run)
    # SQLite, also Python's, cannot open the long path itself
    if rows(alias) != captured:
        return fail(f"{what}: {capture} now holds {rows(alias)} rows, not {captured}", run)
    if links(out):
        return fail(f"{what}: symbolic links left in {out}: {links(out)}", run)
    return 0


def check_refused(args, name, change, what):
    """Step 3 for a copy of the capture changed by the SQL statement [change]."""
    capture = long_directory(args.work / name)
    shutil.copytree(args.capture, capture)
    alias = args.work / f"{name}-alias"
    alias.symlink_to(capture, target_is_directory=True)
    db = sqlite3.connect(str(alias / "capture.db"))
    db.execute(change)
    db.commit()
    db.close()
    before = rows(alias)
    out = args.work / f"{name}-merged"
    run = merge(args.infer, args.project_root, capture, out)
    if run.returncode == 0 or rows(out) != (0, 0):
        return fail(f"{what}: exit code {run.returncode}, {rows(out)} rows merged", run)
    if check_left_as_it_was(what, run, out, capture, alias, before) != 0:
        return 1
    print(f"{what}: exit code {run.returncode}, 0 rows merged")
    return 0


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--project-root", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--work", required=True, type=Path)
    parser.add_argument("--source", required=True, type=Path)
    args = parser.parse_args()

    captured = rows(args.capture)
    if captured[0] == 0 or captured[1] == 0:
        return fail(f"{args.capture}: expected procedures and source files, got {captured}")
    if args.work.exists():
        shutil.rmtree(args.work)
    capture = long_directory(args.work)
    shutil.copytree(args.capture, capture)
    length = len(str(capture / "capture.db"))
    if length < 500:
        return fail(f"{capture}: its capture.db path is only {length} characters long")
    alias = args.work / "short-alias"
    alias.symlink_to(capture, target_is_directory=True)

    merged = args.work / "merged"
    run = merge(args.infer, args.project_root, capture, merged)
    if run.returncode != 0 or rows(merged) != captured:
        return fail(f"merge: exit code {run.returncode}, {rows(merged)} rows merged", run)
    if check_left_as_it_was("merge", run, merged, capture, alias, captured) != 0:
        return 1
    print(f"merge of a {length}-character capture.db path: exit code 0, {captured} rows merged")

    index = args.work / "files.index"
    index.write_text(f"{args.source.resolve()}\n")
    extracted = args.work / "extracted"
    run = subprocess.run(
        [
            str(args.infer),
            "debug",
            "--source-files",
            "--project-root",
            str(args.project_root),
            "--results-dir",
            str(extracted),
            "--changed-files-index",
            str(index),
            "--extract-capture-from",
            str(capture),
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    if run.returncode != 0 or rows(extracted) != captured:
        return fail(f"extraction: exit code {run.returncode}, {rows(extracted)} rows", run)
    if check_left_as_it_was("extraction", run, extracted, capture, alias, captured) != 0:
        return 1
    print(f"extraction from a {length}-character capture.db path: exit code 0, {captured} rows")

    refused = [
        ("previous-columns", "ALTER TABLE source_files RENAME COLUMN target_v2 TO target"),
        ("no-format-version", "PRAGMA user_version = 0"),
    ]
    return sum(
        check_refused(args, name, change, f"merge of a {length}-character capture.db path, {name}")
        for name, change in refused
    )


if __name__ == "__main__":
    sys.exit(main())
