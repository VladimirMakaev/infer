#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that every path copying rows from other results directories refuses another format.

Those paths are --merge-capture, --merge-summaries, debug --extract-capture-from and debug
--complete-capture-from. Each database records the cfg_format version it was written in (SQLite
user_version) and builds before recorded none (0). Lowering it in a fresh database, or setting it
to 0, gives a database of another format with the same tables. With 0 the run state goes too:
build systems cache captures without it. The build before this one also stored
source_files.target where this one stores source_files.target_v2. Renaming the column back
therefore gives a capture of that format.

1. Control: the capture, unchanged, merges (exit code 0) and its rows reach the merged capture.db.
2. The capture recording the previous version, or none: the merge exits non-zero and the merged
   capture.db holds no procedure and no source file, with and without --keep-going.
3. A --genrule-mode capture merges. Recording none, it is refused as in 2. So is a capture
   recording none, with or without a global type environment, after the merged control, which has
   one: the merged capture.db holds no row and no global type environment is published, also with
   --no-unix-fork.
4. Extraction of the capture's source file copies all its rows. From the capture recording none,
   it exits non-zero and copies none.
5. Completion of an emptied copy of the capture, missing all its procedures, copies them back.
   From the capture recording none, it exits non-zero and copies none.
6. Summaries of an analyzed copy merge with --merge-summaries. Recording the previous version,
   or none, also when listed after current ones, they are refused and no summary is copied.
7. The capture with the column renamed back: refused as in 2.

Every step runs even when an earlier one fails, so that a failure lists all the broken paths.
"""

import argparse
import itertools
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


def summaries(results_dir):
    """The number of summaries in a results directory's results.db; 0 when it has none."""
    db_path = results_dir / "results.db"
    if not db_path.exists():
        return 0
    db = sqlite3.connect(str(db_path))
    try:
        return db.execute("SELECT count(*) FROM specs").fetchone()[0]
    finally:
        db.close()


def source_file_columns(db_path):
    db = sqlite3.connect(str(db_path))
    try:
        return [row[1] for row in db.execute("PRAGMA table_info(source_files)")]
    finally:
        db.close()


def db_version(db_path):
    db = sqlite3.connect(str(db_path))
    try:
        return db.execute("PRAGMA user_version").fetchone()[0]
    finally:
        db.close()


def run_infer(infer, *args):
    return subprocess.run(
        [str(infer), *args], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True
    )


def merge(infer, project_root, capture, out, extra=()):
    if out.exists():
        shutil.rmtree(out)
    return run_infer(
        infer,
        "capture",
        *extra,
        "--project-root",
        str(project_root),
        "--results-dir",
        str(out),
        "--merge-capture",
        str(capture.resolve()),
    )


def debug(args, out, *flags):
    return run_infer(
        args.infer,
        "debug",
        "--source-files",
        "--project-root",
        str(args.project_root),
        "--results-dir",
        str(out),
        *flags,
    )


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
    # the error invites a retry with --keep-going, so that must not get the capture merged either
    for extra in ([], ["--keep-going"]):
        refused = merge(args.infer, args.project_root, capture, args.refused, extra)
        what_extra = " ".join([what] + extra)
        if refused.returncode == 0:
            return fail(f"{what_extra} was merged (exit code 0)", refused)
        if rows(args.refused) != (0, 0):
            return fail(f"{what_extra} left {rows(args.refused)} rows", refused)
        print(f"{what_extra}: exit code {refused.returncode}, 0 rows merged")
    return 0


def check_merges(args, work, old_versions):
    """Steps 2 and 3."""
    failures = 0
    for version in old_versions:
        capture = copy_with_version(args.capture, work / "infer-out-version", "capture.db", version)
        failures += check_refused(args, capture, f"a capture of cfg_format {version}")

    genrule = work / "infer-out-genrule"
    if genrule.exists():
        shutil.rmtree(genrule)
    captured = run_infer(
        args.infer, "capture", "--genrule-mode", "--project-root", str(args.project_root),
        "--results-dir", str(genrule), "--", "clang", "-c", str(args.source),
    )
    if captured.returncode != 0 or rows(genrule) == (0, 0):
        return failures + fail(f"the --genrule-mode capture exited {captured.returncode}", captured)
    if (genrule / ".infer_runstate.json").exists():
        return failures + fail(f"{genrule}: the --genrule-mode capture kept its run state")
    accepted = merge(args.infer, args.project_root, genrule, args.refused)
    if accepted.returncode != 0 or rows(args.refused) != rows(genrule):
        failures += fail(f"the --genrule-mode capture's merge exited {accepted.returncode}", accepted)
    else:
        print(f"a --genrule-mode capture: exit code 0, {rows(genrule)} rows merged")
    old_genrule = copy_with_version(genrule, work / "infer-out-version", "capture.db", 0)
    failures += check_refused(args, old_genrule, "a --genrule-mode capture of no cfg_format")

    # the type environments are merged while the rows are
    if not (args.control / ".global.tenv").exists():
        return failures + fail(f"{args.control}: the merged control has no global type environment")
    olds = [
        (copy_with_version(args.capture, work / "infer-out-version", "capture.db", 0), ""),
        (
            copy_with_version(args.control, work / "infer-out-version-tenv", "capture.db", 0),
            " with a global type environment",
        ),
    ]
    for (old, with_tenv), extra in itertools.product(olds, ([], ["--no-unix-fork"])):
        if args.refused.exists():
            shutil.rmtree(args.refused)
        refused = run_infer(
            args.infer, "capture", *extra, "--project-root", str(args.project_root),
            "--results-dir", str(args.refused), "--merge-capture", str(args.control.resolve()),
            "--merge-capture", str(old.resolve()),
        )
        what = " ".join([f"the control, then a capture of no cfg_format{with_tenv}"] + extra)
        tenv = (args.refused / ".global.tenv").exists()
        if refused.returncode == 0 or rows(args.refused) != (0, 0) or tenv:
            failures += fail(
                f"{what}: exit code {refused.returncode}, {rows(args.refused)} rows, global type "
                f"environment {'published' if tenv else 'absent'}",
                refused,
            )
        else:
            print(f"{what}: exit code {refused.returncode}, 0 rows, no global type environment")
    return failures


def check_extraction(args, work):
    """Step 4."""
    index = work / "infer-out-files.index"
    index.write_text(f"{args.source.resolve()}\n")
    out = work / "infer-out-extracted"

    def extract(capture):
        if out.exists():
            shutil.rmtree(out)
        return debug(
            args, out, "--changed-files-index", str(index), "--extract-capture-from",
            str(capture.resolve()),
        )

    failures = 0
    accepted = extract(args.capture)
    if accepted.returncode != 0 or rows(out) != rows(args.capture):
        failures += fail(f"extraction: exit code {accepted.returncode}, {rows(out)} rows", accepted)
    else:
        print(f"extraction: exit code 0, {rows(out)} rows")
    old = copy_with_version(args.capture, work / "infer-out-version", "capture.db", 0)
    refused = extract(old)
    if refused.returncode == 0 or rows(out) != (0, 0):
        failures += fail(
            f"extraction from a capture of no cfg_format: exit code {refused.returncode}, "
            f"{rows(out)} rows",
            refused,
        )
    else:
        print(f"extraction from a capture of no cfg_format: exit code {refused.returncode}, 0 rows")
    return failures


def check_completion(args, work):
    """Step 5."""
    target = work / "infer-out-completed"

    def complete(capture):
        if target.exists():
            shutil.rmtree(target)
        shutil.copytree(args.capture, target)
        db = sqlite3.connect(str(target / "capture.db"))
        proc_uids = [row[0] for row in db.execute("SELECT proc_uid FROM procedures")]
        db.execute("DELETE FROM procedures")
        db.execute("DELETE FROM source_files")
        db.commit()
        db.close()
        (target / "missing-procedures").write_text("".join(f"{uid}\n" for uid in proc_uids))
        (target / "missing-source-files").write_text("")
        return debug(args, target, "--complete-capture-from", str(capture.resolve()))

    failures = 0
    accepted = complete(args.capture)
    if accepted.returncode != 0 or rows(target) != rows(args.capture):
        failures += fail(
            f"completion: exit code {accepted.returncode}, {rows(target)} rows", accepted
        )
    else:
        print(f"completion: exit code 0, {rows(target)} rows")
    old = copy_with_version(args.capture, work / "infer-out-version", "capture.db", 0)
    refused = complete(old)
    if refused.returncode == 0 or rows(target) != (0, 0):
        failures += fail(
            f"completion from a capture of no cfg_format: exit code {refused.returncode}, "
            f"{rows(target)} rows",
            refused,
        )
    else:
        print(f"completion from a capture of no cfg_format: exit code {refused.returncode}, 0 rows")
    return failures


def check_summaries(args, work, old_versions):
    """Step 6."""
    analyzed = work / "infer-out-summaries"
    target = work / "infer-out-merged-summaries"
    if analyzed.exists():
        shutil.rmtree(analyzed)
    shutil.copytree(args.control, analyzed)
    run = run_infer(
        args.infer, "analyze", "--pulse-only", "--project-root", str(args.project_root),
        "--results-dir", str(analyzed),
    )
    if run.returncode != 0 or summaries(analyzed) == 0:
        return fail(f"analyzing {analyzed}: exit code {run.returncode}", run)

    def merge_summaries(*sources):
        # into a capture without summaries, so that any summary in it was merged
        if target.exists():
            shutil.rmtree(target)
        shutil.copytree(args.control, target)
        flags = [flag for s in sources for flag in ("--merge-summaries", str(s.resolve()))]
        return run_infer(
            args.infer, "report", "--project-root", str(args.project_root),
            "--results-dir", str(target), *flags,
        )

    failures = 0
    accepted = merge_summaries(analyzed)
    if accepted.returncode != 0 or summaries(target) != summaries(analyzed):
        failures += fail(
            f"summaries: exit code {accepted.returncode}, {summaries(target)} merged", accepted
        )
    else:
        print(f"summaries: exit code 0, {summaries(target)} merged")
    for version in old_versions:
        old = copy_with_version(analyzed, work / "infer-out-version", "results.db", version)
        for sources, what in (((old,), ""), ((analyzed, old), " after current ones")):
            refused = merge_summaries(*sources)
            what = f"summaries of cfg_format {version}{what}"
            if refused.returncode == 0 or summaries(target) != 0:
                failures += fail(
                    f"{what}: exit code {refused.returncode}, {summaries(target)} merged", refused
                )
            else:
                print(f"{what}: exit code {refused.returncode}, 0 merged")
    return failures


def check_previous_columns(args):
    """Step 7, which changes the capture: last."""
    db_path = args.capture / "capture.db"
    db = sqlite3.connect(str(db_path))
    db.execute("ALTER TABLE source_files RENAME COLUMN target_v2 TO target")
    db.commit()
    db.close()
    columns = source_file_columns(db_path)
    if "target" not in columns or "target_v2" in columns:
        return fail(f"{db_path}: expected the previous format's columns, got {columns}")
    return check_refused(args, args.capture, "a capture of the previous format")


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
    print(f"control: exit code 0, {captured} rows merged")

    failures = 0
    current = db_version(args.capture / "capture.db")
    if current < 1:
        failures += fail(f"{args.capture}: its capture.db records no cfg_format version")
        current = 1
    old_versions = sorted({current - 1, 0}, reverse=True)
    work = args.refused.parent
    failures += check_merges(args, work, old_versions)
    failures += check_extraction(args, work)
    failures += check_completion(args, work)
    failures += check_summaries(args, work, old_versions)
    failures += check_previous_columns(args)
    if failures:
        return fail(f"{failures} checks failed")
    return 0


if __name__ == "__main__":
    sys.exit(main())
