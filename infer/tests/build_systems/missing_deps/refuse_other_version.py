#!/usr/bin/env python3

# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that extracting, completing and merging summaries refuse data of another version.

Every database records the version of the data it stores marshalled as its user_version. The
three commands below used to copy the type environments, procedures or summaries of a results
directory made with another version byte for byte, so the analysis misread them. Each now stops
with the incompatible format message before copying anything, and leaves the results directory
it would have written to byte for byte as it was. dist.py runs the same commands on data of the
same version. Each command checks the database it copies from, at the literal path given, even
when the path looks percent-encoded or is a relative path that starts like a URI.
"""

import hashlib
import os
import shutil
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path

INFER = os.environ.get("INFER_BIN")
ROOT = Path(sys.path[0])


def set_user_version(database: Path, version: int) -> None:
    # closing the connection checkpoints the write into the database file itself
    db = sqlite3.connect(database)
    try:
        db.execute(f"PRAGMA user_version={version}")
        db.commit()
    finally:
        db.close()


def tree_digest(directory: Path) -> str:
    """the name and content of every file under [directory]"""
    content = hashlib.sha256()
    for path in sorted(directory.rglob("*")):
        content.update(str(path.relative_to(directory)).encode())
        if path.is_file():
            content.update(path.read_bytes())
    return content.hexdigest()


def add_marker_summary(database: Path) -> None:
    """a copy of one summary under a procedure id no analysis makes"""
    db = sqlite3.connect(database)
    try:
        db.execute("CREATE TEMP TABLE marker AS SELECT * FROM specs LIMIT 1")
        db.execute("UPDATE marker SET proc_uid = 'marker'")
        db.execute("INSERT INTO specs SELECT * FROM marker")
        db.commit()
    finally:
        db.close()


def has_marker_summary(database: Path) -> bool:
    db = sqlite3.connect(database)
    try:
        return db.execute("SELECT count(*) FROM specs WHERE proc_uid = 'marker'").fetchone()[0] > 0
    finally:
        db.close()


def run(*args, refused=False, cwd=ROOT):
    result = subprocess.run([INFER, *map(str, args)], capture_output=True, text=True, cwd=cwd)
    output = result.stdout + result.stderr
    if refused:
        assert result.returncode != 0 and "Incompatible formats" in output, output
    else:
        assert result.returncode == 0, output
    return output


def main():
    with tempfile.TemporaryDirectory(prefix="missing-deps-data-version-") as temporary:
        root = Path(temporary)
        index = root / "a.index"
        index.write_text("src/a.c")
        capture, older = root / "capture", root / "older-capture"
        run("capture", "-o", capture, "--buck", "--", "clang", "-c", "src/a.c", "src/b.c")
        shutil.copytree(capture, older)
        set_user_version(older / "capture.db", 0)

        # directories named like the percent-encoding of a sibling's name
        shutil.copytree(capture, root / "slot one")
        shutil.copytree(older, root / "slot%20one")
        shutil.copytree(capture, root / "lone%20slot")

        # extraction, into a results directory that holds a capture already
        extracted = root / "extracted"
        shutil.copytree(capture, extracted)
        before = tree_digest(extracted)
        for source in [older, root / "slot%20one"]:
            run("debug", "--source-files", "-o", extracted, "--changed-files-index", index,
                "--extract-capture-from", source, refused=True)
            assert tree_digest(extracted) == before, "a refused extraction wrote"
        run("debug", "--source-files", "-o", root / "extracted-lone", "--changed-files-index",
            index, "--extract-capture-from", root / "lone%20slot")
        run("debug", "--source-files", "-o", extracted, "--changed-files-index", index,
            "--extract-capture-from", capture)

        # completion of an analysis that misses dependencies
        run("analyze", "-o", extracted, "--log-missing-deps", "--no-progress-bar", "--no-report",
            "--changed-files-index", index)
        before = tree_digest(extracted)
        for source in [older, root / "slot%20one"]:
            run("debug", "--source-files", "-o", extracted, "--changed-files-index", index,
                "--complete-capture-from", source, refused=True)
            assert tree_digest(extracted) == before, "a refused completion wrote"
        output = run("debug", "--source-files", "-o", extracted, "--changed-files-index", index,
                     "--complete-capture-from", root / "lone%20slot")
        assert "MODIFIED" in output, output

        # merging summaries
        run("analyze", "-o", extracted, "--no-progress-bar", "--no-report",
            "--changed-files-index", index)
        summaries, older_summaries = root / "summaries", root / "older-summaries"
        shutil.copytree(extracted, summaries)
        shutil.copytree(extracted, older_summaries)
        set_user_version(older_summaries / "results.db", 0)
        before = tree_digest(summaries)
        run("report", "-o", summaries, "--merge-summaries", older_summaries, refused=True)
        assert tree_digest(summaries) == before, "a refused summary merge wrote"
        run("report", "-o", summaries, "--merge-summaries", extracted)
        # relative paths: "file:slot" is a results directory, not a URI naming "slot"
        shutil.copytree(extracted, root / "file:slot")
        shutil.copytree(older_summaries, root / "slot")
        add_marker_summary(root / "slot" / "results.db")
        before = tree_digest(summaries)
        run("report", "-o", summaries, "--merge-summaries", "slot", refused=True, cwd=root)
        assert tree_digest(summaries) == before, "a refused summary merge wrote"
        run("report", "-o", summaries, "--merge-summaries", "file:slot", cwd=root)
        assert not has_marker_summary(summaries / "results.db"), "merged slot for file:slot"


main()
