#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that --merge-capture and --merge-summaries refuse results of a previous format.

The build before this one stored source_files.target; this one stores a value of another type in
source_files.target_v2, and the rename is the only difference between the two formats. Renaming
the column of a fresh capture back therefore gives a capture of the previous format without
needing the previous build. Formats also differ by the cfg_format version, with the same tables:
each database records it (sqlite user_version), and builds before it recorded none (0). Lowering
it or setting it to 0 gives such a database.

1. Control: the capture, unchanged, merges (exit code 0) and its rows reach the merged capture.db.
2. The same capture recording the previous cfg_format version, or none and without its run state:
   the merge exits non-zero and the merged capture.db holds no procedure and no source file, with
   and without --keep-going.
3. A --genrule-mode capture, which build systems cache without its run state, merges; recording
   no version, as before, it is refused.
4. Summaries: an analyzed results directory merges with --merge-summaries (exit code 0); recording
   the previous cfg_format version, or none and without its run state, it is refused.
5. The capture with the column renamed back: refused as in 2.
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


def run_infer(infer, *args):
    return subprocess.run(
        [str(infer), *args], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True
    )


def db_version(db_path):
    db = sqlite3.connect(str(db_path))
    try:
        return db.execute("PRAGMA user_version").fetchone()[0]
    finally:
        db.close()


def copy_with_version(source, target, db_name, version):
    """[target]: a copy of the results directory [source] whose [db_name] records [version]; with
    version 0 (none recorded), also without its run state."""
    if target.exists():
        shutil.rmtree(target)
    shutil.copytree(source, target)
    db = sqlite3.connect(str(target / db_name))
    db.execute(f"PRAGMA user_version = {version}")
    db.commit()
    db.close()
    if version == 0:
        (target / ".infer_runstate.json").unlink(missing_ok=True)
    return target


def fail(message, run=None):
    print(message, file=sys.stderr)
    if run is not None:
        print(run.stdout, file=sys.stderr)
    return 1


def check_refused(args, capture, what):
    for extra in ([], ["--keep-going"]):
        refused = merge(args.infer, args.project_root, capture, args.refused, extra)
        what_extra = " ".join([what] + extra)
        if refused.returncode == 0:
            return fail(f"{what_extra} was merged (exit code 0)", refused)
        if rows(args.refused) != (0, 0):
            return fail(f"{what_extra} left {rows(args.refused)} rows", refused)
        print(f"{what_extra}: exit code {refused.returncode}, 0 rows merged")
    return 0


def check_versions(args):
    """Steps 2 to 4 of the module documentation; returns the exit code."""
    work = args.refused.parent
    current = db_version(args.capture / "capture.db")
    if current < 1:
        return fail(f"{args.capture}: its capture.db records no cfg_format version")
    for version in (current - 1, 0):
        capture = copy_with_version(args.capture, work / "infer-out-version", "capture.db", version)
        if check_refused(args, capture, f"a capture of cfg_format {version}") != 0:
            return 1

    genrule = work / "infer-out-genrule"
    if genrule.exists():
        shutil.rmtree(genrule)
    captured = run_infer(
        args.infer, "capture", "--genrule-mode", "--project-root", str(args.project_root),
        "--results-dir", str(genrule), "--", "clang", "-c", str(args.source),
    )
    if captured.returncode != 0 or rows(genrule) == (0, 0):
        return fail(f"the --genrule-mode capture exited {captured.returncode}", captured)
    if (genrule / ".infer_runstate.json").exists():
        return fail(f"{genrule}: the --genrule-mode capture kept its run state")
    accepted = merge(args.infer, args.project_root, genrule, args.refused)
    if accepted.returncode != 0 or rows(args.refused) != rows(genrule):
        return fail(f"the --genrule-mode capture's merge exited {accepted.returncode}", accepted)
    print(f"a --genrule-mode capture: exit code 0, {rows(genrule)} rows merged")
    old_genrule = copy_with_version(genrule, work / "infer-out-version", "capture.db", 0)
    if check_refused(args, old_genrule, "a --genrule-mode capture of no cfg_format") != 0:
        return 1

    summaries = work / "infer-out-summaries"
    merged_summaries = work / "infer-out-merged-summaries"
    for out in (summaries, merged_summaries):
        if out.exists():
            shutil.rmtree(out)
    shutil.copytree(args.control, summaries)
    analyzed = run_infer(
        args.infer, "analyze", "--pulse-only", "--project-root", str(args.project_root),
        "--results-dir", str(summaries),
    )
    if analyzed.returncode != 0:
        return fail(f"analyzing {summaries} exited {analyzed.returncode}", analyzed)
    shutil.copytree(summaries, merged_summaries)

    def merge_summaries(source):
        return run_infer(
            args.infer, "report", "--project-root", str(args.project_root),
            "--results-dir", str(merged_summaries), "--merge-summaries", str(source.resolve()),
        )

    accepted = merge_summaries(summaries)
    if accepted.returncode != 0:
        return fail(f"merging the summaries of {summaries} exited {accepted.returncode}", accepted)
    print("summaries of this cfg_format: exit code 0")
    for version in (current - 1, 0):
        old = copy_with_version(summaries, work / "infer-out-version", "results.db", version)
        refused = merge_summaries(old)
        if refused.returncode == 0:
            return fail(f"summaries of cfg_format {version} were merged (exit code 0)", refused)
        print(f"summaries of cfg_format {version}: exit code {refused.returncode}")
    return 0


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--project-root", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--control", required=True, type=Path)
    parser.add_argument("--refused", required=True, type=Path)
    parser.add_argument("--source", required=True, type=Path)
    args = parser.parse_args()

    captured = rows(args.capture)
    if captured[0] == 0 or captured[1] == 0:
        return fail(f"{args.capture}: expected procedures and source files, got {captured}")

    control = merge(args.infer, args.project_root, args.capture, args.control)
    if control.returncode != 0:
        return fail(f"control: the unchanged capture's merge exited {control.returncode}", control)
    if rows(args.control) != captured:
        return fail(f"control: merged {rows(args.control)} rows, the capture holds {captured}")

    if check_versions(args) != 0:
        return 1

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
