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
2. A copy whose capture.db says it holds procedures of an older layout (user_version 0, as in a
   capture made before the layout was recorded there): the merge exits non-zero and merges
   nothing, with and without --keep-going.
3. A copy in procedure format 2, the format before procedures.weak_definition: the columns are
   removed and user_version is 2. The merge is refused as in 2, with the message that asks for a
   new capture, and so are extracting from it (debug --extract-capture-from) and completing a
   capture from it (debug --complete-capture-from). Analysis results whose procedures have the
   columns of format 2 are refused by report --merge-summaries, with the message that asks for a
   new analysis.
4. A copy whose run state names an older procedure format: analyzing it is refused.
5. The same capture with the column renamed back: the merge exits non-zero and the merged
   capture.db holds no procedure and no source file, with and without --keep-going.
"""

import re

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


def run_infer(infer, *arguments):
    return subprocess.run(
        [str(infer), *[str(argument) for argument in arguments]],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )


# the procedures table of format 2, before procedures.weak_definition, made from a current one
FORMAT_2_PROCEDURES = """
    CREATE TABLE procedures_format_2
      ( proc_uid TEXT PRIMARY KEY NOT NULL
      , proc_attributes BLOB NOT NULL
      , cfg BLOB
      , callees BLOB NOT NULL
      );
    INSERT INTO procedures_format_2 SELECT proc_uid, proc_attributes, cfg, callees
      FROM procedures;
    DROP TABLE procedures;
    ALTER TABLE procedures_format_2 RENAME TO procedures;
    PRAGMA user_version = 2;
    """


def copy_capture(capture, suffix):
    copy = capture.parent / (capture.name + suffix)
    if copy.exists():
        shutil.rmtree(copy)
    shutil.copytree(capture, copy)
    return copy


def refuse_merge(infer, project_root, capture, out, what, message=None):
    """None if merging [capture] fails and merges nothing, with and without --keep-going, saying
    [message] if given."""
    for extra in ([], ["--keep-going"]):
        refused = merge(infer, project_root, capture, out, extra)
        label = " ".join([what] + extra)
        if refused.returncode == 0:
            return fail(f"{label} was merged (exit code 0)", refused)
        if rows(out) != (0, 0):
            return fail(f"{label} left {rows(out)} rows", refused)
        if message is not None and message not in refused.stdout:
            return fail(f"{label} was refused without the message: {message}", refused)
        print(f"{label}: exit code {refused.returncode}, 0 rows merged")
    return None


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

    # a capture whose procedures have an older layout
    old_layout = copy_capture(args.capture, "-old-layout")
    db = sqlite3.connect(str(old_layout / "capture.db"))
    current = db.execute("PRAGMA user_version").fetchone()[0]
    db.execute("PRAGMA user_version = 0")
    db.commit()
    db.close()
    if current == 0:
        return fail(f"{args.capture}: its capture.db records no procedure format")
    error = refuse_merge(
        args.infer, args.project_root, old_layout, args.refused, "a capture of an older layout"
    )
    if error is not None:
        return error

    # a capture in procedure format 2, before procedures.weak_definition
    format_2 = copy_capture(args.capture, "-format-2")
    db = sqlite3.connect(str(format_2 / "capture.db"))
    db.executescript(FORMAT_2_PROCEDURES)
    db.close()
    message = (
        f"The capture in {format_2.resolve()} was written with procedure format INT <2>, but"
        f" this infer reads format {current}; capture it again with this infer before merging it."
    )
    error = refuse_merge(
        args.infer, args.project_root, format_2, args.refused, "a capture of format 2", message
    )
    if error is not None:
        return error
    # nor is anything extracted from it
    index = Path("infer-out-extract.index")
    index.write_text("codetoanalyze/c/capture-merge-previous-format/merged.c\n")
    extracted = subprocess.run(
        [
            str(args.infer),
            "debug",
            "--project-root",
            str(args.project_root),
            "--results-dir",
            "infer-out-extracted",
            "--source-files",
            "--extract-capture-from",
            str(format_2.resolve()),
            "--changed-files-index",
            str(index.resolve()),
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    extract_message = message.replace("before merging it", "before extracting from it")
    if extracted.returncode == 0 or extract_message not in extracted.stdout:
        return fail("a capture of format 2 was extracted from, or refused otherwise", extracted)
    print(f"extracting from a capture of format 2: exit code {extracted.returncode}")
    # nor is a capture completed from it
    to_complete = copy_capture(args.capture, "-to-complete")
    (to_complete / "missing-procedures").write_text("")
    (to_complete / "missing-source-files").write_text("")
    completed = run_infer(
        args.infer,
        "debug",
        "--project-root",
        args.project_root,
        "--results-dir",
        to_complete,
        "--source-files",
        "--complete-capture-from",
        format_2.resolve(),
    )
    complete_message = message.replace("before merging it", "before completing a capture from it")
    if completed.returncode == 0 or complete_message not in completed.stdout:
        return fail("a capture was completed from one of format 2, or refused otherwise", completed)
    print(f"completing a capture from one of format 2: exit code {completed.returncode}")

    # analysis results whose procedures have the columns of format 2: their summaries are not merged
    analyzed = copy_capture(args.capture, "-analyzed")
    analysis = run_infer(
        args.infer, "analyze", "--pulse-only", "--project-root", args.project_root,
        "--results-dir", analyzed,
    )
    if analysis.returncode != 0:
        return fail(f"analyzing a copy of the capture exited {analysis.returncode}", analysis)
    old_results = copy_capture(analyzed, "-format-2")
    db = sqlite3.connect(str(old_results / "results.db"))
    db.executescript(FORMAT_2_PROCEDURES.replace("PRAGMA user_version = 2;", ""))
    db.close()
    summaries = run_infer(
        args.infer, "report", "--project-root", args.project_root, "--results-dir", analyzed,
        "--merge-summaries", old_results.resolve(),
    )
    summaries_message = (
        f"The results in {old_results.resolve()} were written with another layout of procedures"
        " than this infer's; analyze them again with this infer before merging its summaries."
    )
    if summaries.returncode == 0 or summaries_message not in summaries.stdout:
        return fail("summaries of format 2 were merged, or refused otherwise", summaries)
    print(f"merging summaries of format 2: exit code {summaries.returncode}")

    # a results directory whose run state names an older procedure format
    old_run_state = copy_capture(args.capture, "-old-run-state")
    state_path = old_run_state / ".infer_runstate.json"
    state = state_path.read_text()
    older, count = re.subn(
        r"cfg_format: (\d+)", lambda m: f"cfg_format: {int(m.group(1)) - 1}", state
    )
    if count != 1:
        return fail(f"{state_path}: expected one cfg_format in the run state")
    state_path.write_text(older)
    analyzed = subprocess.run(
        [
            str(args.infer),
            "analyze",
            "--project-root",
            str(args.project_root),
            "--results-dir",
            str(old_run_state),
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    if analyzed.returncode == 0:
        return fail("a results directory of an older procedure format was analyzed", analyzed)
    if "Incompatible formats" not in analyzed.stdout:
        return fail(
            "a results directory of an older procedure format was refused otherwise", analyzed
        )
    print(f"a results directory of an older procedure format: exit code {analyzed.returncode}")

    db_path = args.capture / "capture.db"
    db = sqlite3.connect(str(db_path))
    db.execute("ALTER TABLE source_files RENAME COLUMN target_v2 TO target")
    db.commit()
    db.close()
    columns = source_file_columns(db_path)
    if "target" not in columns or "target_v2" in columns:
        return fail(f"{db_path}: expected the previous format's columns, got {columns}")

    # the error invites a retry with --keep-going, so that must not get the capture merged either
    error = refuse_merge(
        args.infer, args.project_root, args.capture, args.refused, "a capture of the previous format"
    )
    if error is not None:
        return error
    print(f"control: exit code 0, {captured} rows merged")
    return 0


if __name__ == "__main__":
    sys.exit(main())
