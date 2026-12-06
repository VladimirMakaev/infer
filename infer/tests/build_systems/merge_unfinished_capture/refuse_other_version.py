#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check how a merge treats the data version a capture records.

A capture records the version of the data it stores marshalled as the user_version of its
database. A merge used to copy the type environments of a capture made with another version into
the merged results directory, where the analysis misread them. The merge now stops with the
incompatible format message before anything is merged, both for an older version, the one of an
infer that recorded none, and for a newer one. A capture of the same version still merges, also
from a directory whose path is longer than SQLite accepts, and stays where it was.

The check reads the capture the merge copies: the one at the literal path given, even when the path
looks percent-encoded, and the one under the root that relative capture paths are resolved
against, for its database and its type environment alike. It runs before the results directory
is touched, so a refused merge leaves a populated one exactly as it was, also when the capture
command would have reset it.
"""

import hashlib
import shutil
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path


def user_version(capture: Path, version=None) -> int:
    # closing the connection checkpoints the write into the database file itself
    db = sqlite3.connect(capture / "capture.db")
    try:
        if version is not None:
            db.execute(f"PRAGMA user_version={version}")
            db.commit()
        return db.execute("PRAGMA user_version").fetchone()[0]
    finally:
        db.close()


def merged_rows(results_dir: Path) -> int:
    database = results_dir / "capture.db"
    if not database.exists():
        return 0
    db = sqlite3.connect(database)
    try:
        return sum(
            db.execute(f"SELECT count(*) FROM {table}").fetchone()[0]
            for table in ("source_files", "procedures")
        )
    finally:
        db.close()


def run(*command, cwd=None):
    result = subprocess.run(list(map(str, command)), capture_output=True, text=True, cwd=cwd)
    return result.returncode, result.stdout + result.stderr


def merge(infer, project_root, output, *captures, cwd=None, options=(), build=()):
    command = [infer, "capture", "--project-root", project_root, "-o", output, *options]
    for capture in captures:
        command += ["--merge-capture", capture]
    return run(*command, *build, cwd=cwd)


def tree_digest(directory: Path) -> str:
    """the name and content of every file under [directory]"""
    content = hashlib.sha256()
    for path in sorted(directory.rglob("*")):
        content.update(str(path.relative_to(directory)).encode())
        if path.is_file():
            content.update(path.read_bytes())
    return content.hexdigest()


def refused(code, output, merged) -> bool:
    return code != 0 and "Incompatible formats" in output and merged_rows(merged) == 0


def fail(message: str) -> int:
    print(message, file=sys.stderr)
    return 1


def main(infer: str, project_root: str, capture: str) -> int:
    capture = Path(capture).resolve()
    current = user_version(capture)
    if current == 0:
        return fail(f"{capture}: the capture records no data version")
    with tempfile.TemporaryDirectory(prefix="merge-data-version-") as temporary:
        root = Path(temporary)
        for label, version in [("older", 0), ("newer", current + 1)]:
            other = root / label
            shutil.copytree(capture, other)
            user_version(other, version)
            merged = root / f"merged-{label}"
            code, output = merge(infer, project_root, merged, capture, other)
            if not refused(code, output, merged):
                return fail(f"{label}: the merge was not refused before merging:\n{output}")
        # a results directory holding a capture and its report, which the capture command resets
        # when it has a build command to run or in a Buck clang mode
        original = root / "original"
        shutil.copytree(capture, original)
        code, output = run(infer, "analyze", "--results-dir", original, "--project-root",
                           project_root, "--pulse-only")
        if code != 0 or not (original / "report.json").exists():
            return fail(f"analysing the original capture failed:\n{output}")
        before = tree_digest(original)
        compile_good = ["--", "clang", "-x", "c++", "-c", "good.cpp", "-o", "/dev/null"]
        for label, options, build in [("without a build command", [], []),
                                      ("with a build command", [], compile_good),
                                      ("with --buck-clang", ["--buck-clang"], [])]:
            code, output = merge(infer, project_root, original, root / "older", options=options,
                                 build=build)
            if code == 0 or "Incompatible formats" not in output:
                return fail(f"{label}: the merge into a populated directory was not refused:\n"
                            f"{output}")
            if tree_digest(original) != before:
                return fail(f"{label}: the refused merge changed the populated directory")
        # a directory named like the percent-encoding of its sibling's name, with a space in it
        shutil.copytree(capture, root / "slot one")
        shutil.copytree(root / "older", root / "slot%20one")
        code, output = merge(infer, project_root, root / "merged-encoded", root / "slot%20one")
        if not refused(code, output, root / "merged-encoded"):
            return fail(f"slot%20one: the older capture was not refused:\n{output}")
        shutil.copytree(capture, root / "lone%20slot")
        for name in ["slot one", "lone%20slot"]:
            merged = root / f"merged-{name}"
            code, output = merge(infer, project_root, merged, root / name)
            if code != 0 or merged_rows(merged) != merged_rows(capture):
                return fail(f"{name}: merging the capture failed:\n{output}")
        # a relative capture path in an argument file is under the project root, for the database
        # the merge checks and copies and for the type environment next to it; the current
        # directory holds an older capture and a type environment that is not one
        project, elsewhere = root / "project", root / "elsewhere"
        shutil.copytree(capture, project / "artifact")
        shutil.copytree(root / "older", elsewhere / "artifact")
        (elsewhere / "artifact" / ".global.tenv").write_bytes(b"not a type environment")
        (root / "args").write_text("artifact/capture.db\n")
        merged = root / "merged-relative"
        code, output = merge(infer, project, merged, f"@{root / 'args'}", cwd=elsewhere)
        if code != 0 or merged_rows(merged) != merged_rows(capture):
            return fail(f"merging a relative capture path failed:\n{output}")
        # well past SQLite's limit on the length of a path, in components a file system accepts
        deep = root.joinpath(*(["d" * 200] * 5)) / "capture"
        shutil.copytree(capture, deep)
        merged = root / "merged-deep"
        code, output = merge(infer, project_root, merged, deep)
        if code != 0:
            return fail(f"merging from a path of {len(str(deep))} characters failed:\n{output}")
        if merged_rows(merged) == 0 or merged_rows(merged) != merged_rows(capture):
            return fail(f"merging from a path of {len(str(deep))} characters merged nothing")
        if not (deep / "capture.db").exists():
            return fail("merging from a long path removed the merged capture database")
    return 0


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:]))
