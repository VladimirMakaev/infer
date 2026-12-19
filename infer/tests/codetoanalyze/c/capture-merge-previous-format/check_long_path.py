#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that merging or extracting a capture and merging summaries leave the input as it was,
also when its database path is too long for SQLite.

Infer attaches a database whose path has 500 bytes or more, its conservative cutoff for SQLite's
path length limit, through a symbolic link to its directory made in the results directory's tmp/.
For each database path length in LENGTHS, in bytes (499 is attached directly, the control), each
step runs on its own copy of the input, in a directory whose database path has that length, even
when another step failed:

1. --merge-capture of the capture exits 0 and merges all its rows;
2. debug --extract-capture-from the capture, for its one source file, exits 0 and extracts all
   its rows;
3. --merge-capture of a capture in a format this infer refuses fails copying its rows and merges
   no row;
4. report --merge-summaries of an analysis exits 0 and merges all its summaries;
5. the same for an analysis whose summaries this infer cannot read fails copying them;
6. --merge-capture of a capture whose capture.db is no database fails attaching it.

Then report --merge-summaries is given an analysis by a relative path of 500 bytes or more
starting with a colon, one per spelling in RELATIVE, from another working directory: it must
merge the summaries found from that directory, not those of a clean analysis at the same relative
path below the results directory's tmp/, where the link is made.

After each step every file of the input is as it was, no file was added to or removed from it,
and the results directory holds no symbolic link.
"""

import argparse
import hashlib
import os
import shutil
import sqlite3
import subprocess
import sys
from pathlib import Path

from check_merge_refused import fail, merge, rows

LENGTHS = (499, 500, 657, 659)

NESTED = ":input/" + "a" * 245 + "/" + "b" * 237

# (name, relative directory of the summaries, the directory it resolves to)
RELATIVE = [
    ("colon-nested", NESTED, NESTED),
    ("colon-dotdot", ":input/" + "d/../" * 97 + ".", ":input"),
]

SUMMARIES = ("specs", "issue_logs")


def byte_length(path):
    return len(os.fsencode(str(path)))


def long_directory(parent, length, db_name):
    """A directory below [parent] whose [db_name] path is [length] bytes long, or None."""
    directory = parent.resolve()
    missing = length - byte_length(directory / db_name)
    if missing < 2:
        return None
    while missing > 250:
        directory = directory / ("d" * 200)
        missing -= 201
    directory = directory / ("d" * (missing - 1))
    if byte_length(directory / db_name) != length:
        return None
    return directory


def copy_input(args, source, name, length, db_name):
    """A copy of [source] whose [db_name] path is [length] bytes long, and a short alias of it."""
    directory = long_directory(args.work / name, length, db_name)
    if directory is None:
        return None, None
    shutil.copytree(source, directory)
    alias = args.work / f"{name}-alias"
    alias.symlink_to(directory, target_is_directory=True)
    return directory, alias


def count(db_path, tables):
    db = sqlite3.connect(str(db_path))
    try:
        return tuple(db.execute(f"SELECT count(*) FROM {table}").fetchone()[0] for table in tables)
    finally:
        db.close()


def change(db_path, statement):
    db = sqlite3.connect(str(db_path))
    db.execute(statement)
    db.commit()
    db.close()


def snapshot(directory):
    """The digest of every file below [directory]."""
    digests = {}
    for root, _, files in os.walk(directory):
        for name in files:
            path = os.path.join(root, name)
            with open(path, "rb") as f:
                digests[path] = hashlib.sha256(f.read()).hexdigest()
    return digests


def links(results_dir):
    found = []
    for root, dirs, files in os.walk(results_dir):
        paths = [os.path.join(root, name) for name in dirs + files]
        found += [path for path in paths if os.path.islink(path)]
    return found


def check_left_as_it_was(what, run, out, directory, before):
    after = snapshot(directory)
    added, removed = sorted(after.keys() - before.keys()), sorted(before.keys() - after.keys())
    changed = sorted(path for path in after.keys() & before.keys() if after[path] != before[path])
    problems = [f"input files {how}: {paths}" for how, paths in
                [("added", added), ("removed", removed), ("changed", changed)] if paths]
    if links(out):
        problems.append(f"symbolic links left in {out}: {links(out)}")
    return fail(f"{what}: {'; '.join(problems)}", run) if problems else 0


def run_infer(args, command, cwd=None):
    return subprocess.run(
        [str(args.infer), *command], cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
        text=True,
    )


def extract(args, directory, out):
    index = args.work / "files.index"
    index.write_text(f"{args.source.resolve()}\n")
    command = ["debug", "--source-files", "--project-root", str(args.project_root)]
    command += ["--results-dir", str(out), "--changed-files-index", str(index)]
    return run_infer(args, command + ["--extract-capture-from", str(directory)])


def merge_summaries(args, summaries, out):
    if out.exists():
        shutil.rmtree(out)
    shutil.copytree(args.capture, out)
    command = ["report", "--project-root", str(args.project_root), "--results-dir", str(out)]
    return run_infer(args, command + ["--merge-summaries", str(summaries)])


def step(args, name, length, source, db_name, prepare, act, expect):
    """Copy [source] for step [name], [prepare] the copy's database through its alias, [act] on the
    copy, then check [expect] of the run and its results directory and the copy."""
    what = f"{name} at a {length}-byte {db_name} path"
    directory, alias = copy_input(args, source, f"{length}-{name}", length, db_name)
    if directory is None:
        return fail(f"{what}: no such path can be made below {args.work}")
    prepare(alias / db_name)
    before = snapshot(directory)
    out = args.work / f"{length}-{name}-out"
    run = act(directory, out)
    problem = expect(run, out)
    if problem:
        return fail(f"{what}: {problem}", run)
    if check_left_as_it_was(what, run, out, directory, before) != 0:
        return 1
    print(f"{what}: exit code {run.returncode}, input left as it was", flush=True)
    return 0


def check_length(args, length, captured, analysed):
    """Steps 1 to 6 at a [length]-byte database path."""

    def capture_merge(directory, out):
        return merge(args.infer, args.project_root, directory, out)

    def summaries_merge(directory, out):
        return merge_summaries(args, directory, out)

    def merged(expected):
        return lambda run, out: (run.returncode != 0 or rows(out) != expected) and (
            f"exit code {run.returncode}, {rows(out)} rows merged, not {expected}"
        )

    def summaries_merged(run, out):
        got = count(out / "results.db", SUMMARIES)
        return (run.returncode != 0 or got != analysed) and (
            f"exit code {run.returncode}, {got} summaries merged, not {analysed}"
        )

    def failed(reason, merges_no_row=False):
        def expect(run, out):
            if run.returncode == 0 or reason not in run.stdout:
                return f"exit code {run.returncode}, expected a failure {reason}"
            return merges_no_row and rows(out) != (0, 0) and f"{rows(out)} rows merged"

        return expect

    def previous_format(db):
        change(db, "ALTER TABLE source_files RENAME COLUMN target_v2 TO target")

    def unreadable_summaries(db):
        change(db, "ALTER TABLE specs RENAME COLUMN report_summary TO report_summary_v0")

    def no_database(db):
        db.write_bytes(b"this is not a database\n" * 200)

    def nothing(db):
        pass

    capture, analysis = args.capture, args.work / "analysis"
    steps = [
        ("merge", capture, "capture.db", nothing, capture_merge, merged(captured)),
        ("extract", capture, "capture.db", nothing, lambda d, o: extract(args, d, o),
         merged(captured)),
        ("merge-refused", capture, "capture.db", previous_format, capture_merge,
         failed("copying source_files", merges_no_row=True)),
        ("summaries", analysis, "results.db", nothing, summaries_merge, summaries_merged),
        ("summaries-refused", analysis, "results.db", unreadable_summaries, summaries_merge,
         failed("copying specs")),
        ("merge-no-database", capture, "capture.db", no_database, capture_merge,
         failed("attaching database", merges_no_row=True)),
    ]
    return sum(step(args, name, length, *rest) for name, *rest in steps)


def check_relative(args, name, relative, resolved, analysed):
    """The relative --merge-summaries step for one spelling."""
    length = byte_length(relative + "/results.db")
    what = f"summaries given by the {length}-byte relative path {name}"
    if length < 500:
        return fail(f"{what}: too short to need the link")
    invocation = (args.work / f"relative-{name}").resolve()
    shutil.copytree(args.work / "analysis", invocation / resolved)
    (invocation / ":input" / "d").mkdir(exist_ok=True)
    out = invocation / "out"
    shutil.copytree(args.capture, out)
    # the clean analysis the relative path would name from tmp/
    shutil.copytree(args.capture, out / "tmp" / resolved)
    (out / "tmp" / ":input" / "d").mkdir(exist_ok=True)
    before = snapshot(invocation / ":input")
    command = ["report", "--project-root", str(args.project_root), "--results-dir", str(out)]
    run = run_infer(args, command + ["--merge-summaries", relative], cwd=invocation)
    got = count(out / "results.db", SUMMARIES)
    if run.returncode != 0 or got != analysed:
        return fail(f"{what}: exit code {run.returncode}, {got} summaries, not {analysed}", run)
    if check_left_as_it_was(what, run, out, invocation / ":input", before) != 0:
        return 1
    print(f"{what}: exit code 0, the summaries found from its working directory", flush=True)
    return 0


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--project-root", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--work", required=True, type=Path)
    parser.add_argument("--source", required=True, type=Path)
    args = parser.parse_args()
    # the relative steps run from another working directory
    args.infer = Path(os.path.abspath(args.infer))
    args.project_root = Path(os.path.abspath(args.project_root))

    captured = rows(args.capture)
    if captured[0] == 0 or captured[1] == 0:
        return fail(f"{args.capture}: expected procedures and source files, got {captured}")
    if args.work.exists():
        shutil.rmtree(args.work)
    args.work.mkdir(parents=True)
    analysis = args.work / "analysis"
    shutil.copytree(args.capture, analysis)
    run = run_infer(args, ["analyze", "--pulse-only", "--project-root", str(args.project_root),
                           "--results-dir", str(analysis)])
    analysed = count(analysis / "results.db", SUMMARIES)
    if run.returncode != 0 or analysed[0] == 0:
        return fail(f"analysis: exit code {run.returncode}, {analysed} summaries", run)

    failed = [length for length in LENGTHS if check_length(args, length, captured, analysed) != 0]
    failed += [name for name, relative, resolved in RELATIVE
               if check_relative(args, name, relative, resolved, analysed) != 0]
    if failed:
        return fail(f"failed at database paths {failed}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
